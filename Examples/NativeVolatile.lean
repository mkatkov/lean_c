import LeanC.Construction
import Examples.NativeAdmission

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeResources (EventLimit observable)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (event trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Two signed 32-bit inputs, one unsigned byte output, and two temporaries. -/
abbrev signed := ScalarDecl.integer (.fixed .s32)
abbrev byte := ScalarDecl.integer (.fixed .u8)
abbrev slots := [CTypeQualificationVolatile CInt32Type, CTypeQualificationVolatile CInt32Type,
  CTypeQualificationVolatile CUInt8Type, CInt32Type, CInt32Type,
  CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type,
  CFunctionType (CVarScope.cons CUInt8Type (.cons CUInt16Type .nil)) false CInt32Type]
abbrev Scope := ScopedDraft slots
def flag : CVarRef Scope (CTypeQualificationVolatile signed.type) := ⟨0,rfl⟩
def data : CVarRef Scope (CTypeQualificationVolatile signed.type) := ⟨1,rfl⟩
def sink : CVarRef Scope (CTypeQualificationVolatile byte.type) := ⟨2,rfl⟩
abbrev ctx (n : Nat) := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk n)
abbrev rules : Rules (ctx 0).rs := .cons observable .nil
abbrev charge := withExtras oneStepCosts (ctx 0).store

def size (_ : Unit) := 32

instance (allowed : event → Prop) :
    HistoryLaw (eventHistory allowed) observable ((ctx 1).store.get .head) where
  sound _ _ h := by
    obtain ⟨ev,_,eq⟩ := h.single
    change (events _).length ≤ 1
    rw [eq]
    exact Nat.le_refl _

example : True := by
  fail_if_success have _ := certifyVolatileReadIn (resources := sourceResources) (d := signed) (ctx 0) rules size flag (tempId 3)
  trivial

theorem tick : Tick (required rules) charge 32 := by
  intro s t same
  have h := standard_tick 32 s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

def readFlag := certifyVolatileReadIn (resources := sourceResources) (d := signed) (ctx 1) rules size flag (tempId 3)
def readData := certifyVolatileReadIn (resources := sourceResources) (d := signed) (ctx 1) rules size data (tempId 4)
def missing : CheckedInteger Scope (fun _ : Unit => fun _ => none) (.fixed .s32) (fun _ => -1) :=
  .literal .s32 (-1)
def fallback := certifyControlIn (resources := sourceResources) (ctx 0) rules size (bindings := fun _ => fun _ => none)
  (answer := fun _ => -1) (tests := fun _ => 0) (.integer missing.term) (tempId 4)
  (.checked missing) (by intros _ i k x h; contradiction)

/-- flag ? data : -1. Both global accesses are volatile. -/
def choose := certifyEffectfulBranchIn (resources := sourceResources) (ctx 0) rules
  (gc := (ctx 1).store) (yc := (ctx 1).store) (nc := (ctx 0).store)
  (tempId 3) (tempId 4) (size := size) (fun _ => tick) rfl readFlag readData fallback
  (Volatile.delivers Unit .s32 (tempId 0) (tempId 3) Ptrofs.zero)
  (Volatile.delivers Unit .s32 (tempId 1) (tempId 4) Ptrofs.zero)
  (by rintro _ _ _ _ _ _ ⟨_,_,_,rfl⟩; exact ⟨-1,by decide,PTree.gss _ _ _⟩)

abbrev Value := {x : Int // InRange .s32 x}
def bindings (z : Value) : IntegerBindings := fun j => if j = 4 then some (.s32,z.val) else none
def selected : CheckedInteger Scope bindings (.fixed .s32) Subtype.val :=
  .temp _ ⟨4,rfl⟩ (fun _ => rfl) (fun z => z.property)

def write := certifyVolatileIntegerStoreIn (resources := sourceResources) (dst := .fixed .u8) (ctx 1) rules
  (fun _ : Value => 32) sink selected

abbrev guardCost := conditionalContext (ctx 0) rules (ctx 1).store (ctx 1).store (ctx 0).store
abbrev wholeCost := sequenceCost (required rules) charge
  (withExtras choose.bounds guardCost.store) (withExtras write.bounds (ctx 1).store)

theorem estimates_exact :
    choose.steps.val 32 = 5 ∧ choose.space.peak.val 32 = 0 ∧
    choose.space.retained.val 32 = 0 ∧ (guardCost.store.get .head).count = 2 ∧
    (wholeCost.get .head).val 32 = 8 ∧ (wholeCost.get (.tail (.tail .head))).count = 3 :=
  ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

def flagEvent (x : Int) := Volatile.input signed.kind (tempId 0) Ptrofs.zero x
def dataEvent (x : Int) := Volatile.input signed.kind (tempId 1) Ptrofs.zero x
def outEvent (z : Int) := Volatile.output byte.kind (tempId 2) Ptrofs.zero (convertInt .u8 z)

inductive Inputs : trace → Int → Prop where
  | off (x : Int) (fits : InRange .u32 x) (zero : convertInt .s32 x = 0) :
      Inputs [flagEvent x] (-1)
  | on (x y : Int) (fits : InRange .u32 x) (nz : convertInt .s32 x ≠ 0) (bits : InRange .u32 y) :
      Inputs [flagEvent x, dataEvent y] (convertInt .s32 y)

def Observation (tr : trace) (z : Int) :=
  ∃ first, Inputs first z ∧ tr = Eapp first [outEvent z]

structure Ready (ge : genv) (e : env) (m : mem) : Prop where
  first : Volatile.Ready (d := signed) flag ge e m
  second : Volatile.Ready (d := signed) data ge e m
  out : Volatile.Ready (d := byte) sink ge e m

variable {ge : genv} {e : env} {le : temp_env} {m : mem}

private theorem numeric (ge : genv) : Volatile.Numeric (Volatile.symbols ge) signed.kind := by
  intro impossible
  cases impossible

theorem choose_run (ready : Ready ge e m) (xi : ExternalCalls) (fn : function) (c : cont) :
    Executes (required rules) (withExtras choose.bounds guardCost.store)
      32 xi ge fn c e le m choose.code (fun tr le' after =>
        after = m ∧ ∃ z, HoldsInt le' (tempId 4) .s32 z ∧ Inputs tr z) := by
  apply Total.weaken (choose.execute () xi ge fn c e le m ⟨⟨ready.first,numeric ge⟩,?_⟩)
  · rintro xs last ⟨⟨le',after,eq,_,first,mid,mem',x,rest,received,held,traceEq,chosen⟩,cost⟩
    obtain ⟨raw,range,rfl,rfl,valid,rfl,_⟩ := received
    have same := held.unique (y := convertInt .s32 raw) ⟨valid,PTree.gss _ _ _⟩
    subst x
    refine ⟨⟨le',after,eq,?_⟩,cost⟩
    split at chosen
    · rename_i nz
      obtain ⟨_,_,raw',range',rfl,rfl,valid',rfl,_⟩ := chosen
      refine ⟨rfl,convertInt .s32 raw',⟨valid',PTree.gss _ _ _⟩,?_⟩
      rw [traceEq]
      exact .on raw raw' range nz range'
    · rename_i off
      obtain ⟨_,_,rfl,rfl,_,rfl⟩ := chosen
      refine ⟨rfl,-1,⟨by decide,PTree.gss _ _ _⟩,?_⟩
      rw [traceEq]
      exact .off raw range (Decidable.of_not_not off)
  · rintro tr mid mem' x ⟨_,_,_,rfl,_⟩ _
    split
    · exact ⟨(),rfl,ready.second,numeric ge⟩
    · exact ⟨(),rfl,by intro _ _ _ bad; contradiction⟩

def body := statement.Ssequence choose.code write.code

theorem run (ready : Ready ge e m) (xi : ExternalCalls) (fn : function) (c : cont) :
    let start := state.State fn body c e le m
    Total xi ge start fun xs last =>
      (∃ le' z, last = .State fn .Sskip c e le' m ∧ HoldsInt le' (tempId 4) .s32 z ∧ Observation (events xs) z) ∧
      Budget start xs last 8 0 0 ∧ (events xs).length ≤ 3 := by
  intro start
  have actual : Executes (required rules) wholeCost 32 xi ge fn c e le m body
      (fun tr le' after => after = m ∧ ∃ z, HoldsInt le' (tempId 4) .s32 z ∧ Observation tr z) := by
    apply Executes.seq tick (choose_run ready xi fn _)
    rintro tr le' after ⟨eq,z,held,inputs⟩
    subst after
    let arg : Value := ⟨z,held.1⟩
    have envOk : IntegerMatches (bindings arg) le' := by
      intro j k x h
      unfold bindings at h
      split at h
      · subst j; cases Option.some.inj h; exact held.2
      · contradiction
    apply Total.weaken (write.execute arg xi ge fn c e le' m ⟨ready.out,envOk⟩)
    rintro xs last ⟨⟨_,_,eq,traceEq,rfl,rfl⟩,cost⟩
    exact ⟨⟨_,_,eq,rfl,z,held,tr,inputs,congrArg (Eapp tr) traceEq⟩,cost⟩
  apply Total.weaken actual
  rintro xs last ⟨⟨le',_,eq,rfl,z,held,traceEq⟩,time,space,more,_⟩
  exact ⟨⟨le',z,eq,held,traceEq⟩,⟨time,space.space,space.exit⟩,more⟩

end Examples.NativeVolatile
