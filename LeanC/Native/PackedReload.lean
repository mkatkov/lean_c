import LeanC.Native.PackedStore

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {raw value : I → Int} {k : IntKind} {w : Nat}
    {bindings : I → IntegerBindings} {d : IntegerDecl}
    {rhs : CheckedInteger (ScopedDraft scope) bindings d value}
    {field : FieldAccess base source path u' tag v ds (.sliceRead k w)}

/-- Recover the complete carrier at the source position in the actual
post-memory. The read needs no assumption about the updated bytes. -/
theorem initialized_after {ge e m b off bf le tr mid after} {prior x : Int}
    (init : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e m b off bf)
    (post : updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      k w x b le m tr mid after) :
    Mem.store (readChunk (.sliceRead k w)) m b (zOfInt off)
      (carrier (.sliceRead k w) (Packed.replace field.point.2 w prior x)) = some after ∧
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) (Packed.replace field.point.2 w prior x) ge e after b off bf := by
  obtain ⟨envEq,valid,bound,coord,load⟩ := init
  obtain ⟨_,_,_,_,same,written,_⟩ := post
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans same))
  obtain ⟨_,_,slice,_,fits,measured,_⟩ := field.lower.property.exact field.globals rfl
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans measured))
  have position := congrArg Prod.snd (Option.some.inj (field.point_eq.symm.trans (field.located coord)))
  change field.point.2 = positionOf bf at position
  have ok := field.admits valid
  rw [position] at ok ⊢
  have stored := written.exactStore ok (by rw [fits.unsigned field.small]; exact load)
  rw [fits.unsigned field.small] at stored
  have next := Packed.range ok x
  refine ⟨stored,envEq,next,bound,coord,?_⟩
  rw [Mem.load_store_same _ _ _ _ _ _ stored,
    carrier_roundtrip (read_layout field.readable_field slice).2 next]

variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {observed : I → Int}
    {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}

/-- The entry condition shared by the pure and call-based assignments. -/
abbrev Writable (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (prior : Int) (ge : genv) (e : env) (m : mem) (b : block) : Prop :=
  ∃ off bf, InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
    (.sliceRead k w) prior ge e m b off bf ∧
    Mem.valid_access m (readChunk (.sliceRead k w)) b (zOfInt off) .Writable

theorem SameCarrier.chunk (same : field.SameCarrier other) :
    readChunk (.sliceRead k w) = readChunk (.sliceRead j n) := by
  have size := same.size
  cases k <;> cases j <;> first | rfl | contradiction

/-- The two paths may have different bitfield descriptors. Derive the
second one from the declared layout and retain the actual loaded word. -/
theorem SameCarrier.writable (same : field.SameCarrier other)
    {z ge e m b} (ready : field.Writable z ge e m b) :
    other.Writable z ge e m b := by
  obtain ⟨off,bf,⟨ce,ok,binding,coord,loaded⟩,perm⟩ := ready
  have first := congrArg Prod.fst (Option.some.inj ((field.located coord).symm.trans field.point_eq))
  change off = field.point.1 at first
  have atOther : off = other.point.1 := first.trans same.offset
  obtain ⟨out,loc,_,_⟩ := other.atPosition other.point_eq
  rw [same.chunk,atOther] at loaded perm
  exact ⟨_,out,⟨ce,same.range ok,binding,loc,loaded⟩,perm⟩

/-- Identify the store and reestablish writable access, including the
same bytes outside the updated window. -/
theorem Writable.after {ge e m b le tr mid after} {prior x : Int}
    (ready : field.Writable prior ge e m b)
    (post : updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      k w x b le m tr mid after) :
    let word := Packed.replace field.point.2 w prior x
    Mem.store (readChunk (.sliceRead k w)) m b (zOfInt field.point.1)
      (carrier (.sliceRead k w) word) = some after ∧ field.Writable word ge e after b := by
  obtain ⟨off,bf,init,perm⟩ := ready
  have first := congrArg Prod.fst (Option.some.inj ((field.located init.2.2.2.1).symm.trans field.point_eq))
  change off = field.point.1 at first
  subst off
  obtain ⟨store,live⟩ := initialized_after (field := field) init post
  exact ⟨store,_,_,live,Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ perm⟩

open CompCert4Lean.Common.Events (E0)

variable {extras : Rules ctx.rs} {size : I → Nat}
    {left : Option (StoreRhs scope)}
    {origin : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {first : Certified ctx extras source origin size pre post left}
    {blocks : I → block}

theorem Writable.loaded {ge e m b z} (ready : field.Writable z ge e m b) :
    Mem.load (readChunk (.sliceRead k w)) m b (zOfInt field.point.1) =
      some (carrier (.sliceRead k w) z) := by
  obtain ⟨off,_,init,_⟩ := ready
  have eq := congrArg Prod.fst (Option.some.inj ((field.located init.2.2.2.1).symm.trans field.point_eq))
  rw [← show off = field.point.1 from eq]
  exact init.2.2.2.2

def Updated (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw value : I → Int) (bindings : I → IntegerBindings) (blocks : I → block)
    (i : I) (ge : genv) (e : env) (m : mem) : Post := fun tr mid changed =>
  tr = E0 ∧ IntegerMatches ((bindings i).inScope scope) mid ∧
  (∃ prepared, Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
    Mem.store (readChunk (.sliceRead k w)) prepared (blocks i) (zOfInt field.point.1)
      (carrier (.sliceRead k w) (field.updated raw value i)) = some changed) ∧
  field.Writable (field.updated raw value i) ge e changed (blocks i)

/-- A consequence of the existing assignment certificate. The first
operand can have its own call frame. The store itself must be at the
source position and must leave the updated bytes writable. -/
structure Updates (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw value : I → Int) (bindings : I → IntegerBindings) (blocks : I → block)
    (first : Certified ctx extras source origin size pre post left) : Prop where
  covered : first.Covered
  initialized : ∀ i, rawRange (.sliceRead k w) (raw i)
  before : ∀ i xi ge e le m, pre i xi ge e le m → field.Writable (raw i) ge e m (blocks i)
  advance : ∀ i xi ge e le m, pre i xi ge e le m →
    ∀ tr mid changed, post i le m tr mid changed →
      field.Updated raw value bindings blocks i ge e m tr mid changed

theorem PreparedUpdate.updates (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (initial : mem := Mem.empty) :
    field.Updates raw value bindings (fun _ => initial.nextblock)
      (h.assign size extras (fun _ => initial.nextblock)) := by
  refine ⟨h.covered size extras initial,h.initialized,fun _ _ _ _ _ _ ready => ready.2,?_⟩
  rintro i xi ge e le m ⟨temps,ready⟩ tr mid changed ⟨put,_⟩
  obtain ⟨store,live⟩ := Writable.after (field := field) ready put
  exact ⟨put.1,put.2.1.symm ▸ temps,⟨m,Mem.unchanged_on_refl _ _,store⟩,live⟩

namespace Updates

variable (h : field.Updates raw value bindings blocks first)
    [SupportsPure extras ctx.store]

/-- The read uses the second declaration and the updated carrier.
The client can ask for a specific observation using a source proof. -/
def readAs (same : field.SameCarrier other)
    (checked : CExpr.SequenceProof ctx source left next none)
    (result : other.PreparedRead ctx (field.updated raw value) observed)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked first (result.assign size extras) h.covered
    (by
      intro i xi ge e le m ready tr mid changed out
      have live := (h.advance i xi ge e le m ready tr mid changed out).2.2.2
      obtain ⟨off,bf,init,_⟩ := same.writable live
      exact ⟨_,off,bf,init⟩)
    tick keeps

def read (same : field.SameCarrier other)
    (checked : CExpr.SequenceProof ctx source left next none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  h.readAs same checked (same.read value h.covered.domain h.initialized checked.second) tick keeps

variable {decl : IntegerDecl} {z : I → Int} [Supports storeHistory extras ctx.store]

/-- Derive the second store from the *new* carrier. The client supplies
neither a second initialization nor a target precondition. -/
def write (same : field.SameCarrier other)
    (arg : CheckedInteger (ScopedDraft scope) bindings decl z)
    (checked : CExpr.SequenceProof ctx source left next (storeRhs arg.term.expr))
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  let after := same.write value h.covered.domain h.initialized arg checked.second
  Certified.sequence checked first (after.assign size extras blocks) h.covered
    (by
      intro i xi ge e le m ready tr mid changed out
      obtain ⟨_,temps,_,live⟩ := h.advance i xi ge e le m ready tr mid changed out
      exact ⟨temps,same.writable live⟩)
    tick keeps

/-- A second assignment or read takes one transition, plus the two
transitions for sequencing. Retain the actual resource store, including
extensions, from the generic sequence proof. -/
def followingCosts (first : Certified ctx extras source origin size pre post left) :=
  withExtras (sequenceCost standard oneStepCosts (withExtras first.bounds .nil) oneStepCosts) ctx.store

omit [SupportsPure extras ctx.store] in
theorem write_result (same : field.SameCarrier other)
    (arg : CheckedInteger (ScopedDraft scope) bindings decl z)
    (checked : CExpr.SequenceProof ctx source left next (storeRhs arg.term.expr))
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let intermediate := field.updated raw value
    let final := other.updated intermediate z
    ∀ i xi ge fn c e le m, pre i xi ge e le m →
      Executes (required extras) (followingCosts first) (size i) xi ge fn c e le m
        (h.write same arg checked tick keeps).val (fun tr output after =>
          tr = E0 ∧ IntegerMatches ((bindings i).inScope scope) output ∧
          (∃ prepared changed,
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk (.sliceRead k w)) prepared (blocks i) (zOfInt field.point.1)
              (carrier (.sliceRead k w) (intermediate i)) = some changed ∧
            Mem.store (readChunk (.sliceRead j n)) changed (blocks i) (zOfInt other.point.1)
              (carrier (.sliceRead j n) (final i)) = some after) ∧
          other.Writable (final i) ge e after (blocks i)) := by
  intro intermediate final i xi ge fn c e le m ready
  apply Total.weaken ((h.write same arg checked tick keeps).property.2.2.2.2.2 i xi ge fn c e le m ready)
  rintro xs last ⟨⟨output,after,done,t,u,mid,changed,tr,firstOut,put,_⟩,cost⟩
  obtain ⟨rfl,temps,⟨prepared,untouched,written⟩,live⟩ :=
    h.advance i xi ge e le m ready t mid changed firstOut
  obtain ⟨stored,finalLive⟩ := (same.writable live).after put
  rw [put.1] at tr
  exact ⟨⟨output,after,done,tr,put.2.1.symm ▸ temps,
    ⟨prepared,changed,untouched,written,stored⟩,finalLive⟩,cost⟩

omit [Supports storeHistory extras ctx.store] in
theorem read_result (same : field.SameCarrier other)
    (checked : CExpr.SequenceProof ctx source left next none)
    (result : other.PreparedRead ctx (field.updated raw value) observed)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    ∀ i xi ge fn c e le m, pre i xi ge e le m →
      Executes (required extras) (followingCosts first) (size i) xi ge fn c e le m
        (h.readAs same checked result tick keeps).val (fun tr output after =>
          tr = E0 ∧
          (∃ prepared, Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk (.sliceRead k w)) prepared (blocks i) (zOfInt field.point.1)
              (carrier (.sliceRead k w) (field.updated raw value i)) = some after) ∧
          other.Writable (field.updated raw value i) ge e after (blocks i) ∧
          (CompCert4Lean.Lib.Maps.PTree.get (tempId scope.length) output).bind
            (readBack (resultOfRead (.sliceRead j n))) = some (observed i)) := by
  intro i xi ge fn c e le m ready
  apply Total.weaken ((h.readAs same checked result tick keeps).property.2.2.2.2.2 i xi ge fn c e le m ready)
  rintro xs last ⟨⟨output,after,done,t,u,mid,changed,tr,firstOut,rfl,rfl,_,_,_,back⟩,cost⟩
  obtain ⟨rfl,_,store,live⟩ := h.advance i xi ge e le m ready t mid after firstOut
  exact ⟨⟨_,_,done,tr,store,same.writable live,back⟩,cost⟩

end Updates

def PreparedUpdate.storeReload (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    [SupportsPure extras ctx.store] (checked : h.resources.ThenRead)
    (initial : mem := Mem.empty)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  (h.updates size extras initial).readAs (field.sameCarrier field rfl rfl) checked
    (h.reload checked.second) tick keeps

end LeanC.Native.Aggregate.FieldAccess
