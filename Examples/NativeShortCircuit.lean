import LeanC.Construction
import Examples.NativeVolatileRuns

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Both operands are volatile. The right result can be normalized
in place because the test reads its temporary before assigning it. -/
def logical (isAnd : Bool) := certifyShortCircuitIn (resources := sourceResources) isAnd (ctx 0) rules
  (lc := (ctx 1).store) (rc := (ctx 1).store)
  (tempId 3) (tempId 4) (tempId 4) (size := size) (fun _ => tick) readFlag readData
  (Volatile.delivers Unit .s32 (tempId 0) (tempId 3) Ptrofs.zero)
  (Volatile.delivers Unit .s32 (tempId 1) (tempId 4) Ptrofs.zero)

theorem logical_cost (isAnd : Bool) :
    (logical isAnd).steps.val 32 = 9 ∧ (logical isAnd).space.peak.val 32 = 0 ∧
    (logical isAnd).space.retained.val 32 = 0 ∧
    ((Logic.context isAnd (ctx 0) rules (ctx 1).store (ctx 1).store).store.get .head).count = 2 := by
  cases isAnd <;> exact ⟨rfl,rfl,rfl,rfl⟩

/-- The specification uses the two truth tables directly. A missing
second event is observable even when both inputs would yield zero. -/
inductive LogicalInputs : Bool → trace → Int → Prop where
  | andStop (x : Int) (fit : InRange .u32 x) (zero : convertInt .s32 x = 0) :
      LogicalInputs true [flagEvent x] 0
  | orStop (x : Int) (fit : InRange .u32 x) (nz : convertInt .s32 x ≠ 0) :
      LogicalInputs false [flagEvent x] 1
  | andRead (x y : Int) (fit : InRange .u32 x) (nz : convertInt .s32 x ≠ 0) (bits : InRange .u32 y) :
      LogicalInputs true [flagEvent x,dataEvent y] (if convertInt .s32 y ≠ 0 then 1 else 0)
  | orRead (x y : Int) (fit : InRange .u32 x) (zero : convertInt .s32 x = 0) (bits : InRange .u32 y) :
      LogicalInputs false [flagEvent x,dataEvent y] (if convertInt .s32 y ≠ 0 then 1 else 0)

private theorem count_events {store : RStore (ctx 0).rs} {s t xs}
    (h : rules.Holds store 32 s xs t) : (events xs).length ≤ (store.get .head).count := by
  cases store
  exact h.1

theorem logical_run {g : genv} {e : env} {m : mem} (isAnd : Bool)
    (first : Volatile.Ready (d := signed) flag g e m) (second : Volatile.Ready (d := signed) data g e m)
    (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env) :
    let start := state.State f (logical isAnd).code c e le m
    Total xi g start fun xs last =>
      (∃ le' z, last = .State f .Sskip c e le' m ∧ HoldsInt le' (tempId 4) .s32 z ∧
        LogicalInputs isAnd (events xs) z) ∧ Budget start xs last 9 0 0 ∧ (events xs).length ≤ 2 := by
  intro start
  have num : Volatile.Numeric (Volatile.symbols g) signed.kind := by intro bad; cases bad
  obtain ⟨time,peak,kept,cap⟩ := logical_cost isAnd
  apply Total.weaken ((logical isAnd).guarantees () xi g f c e le m ⟨⟨first,num⟩,?_⟩)
  · rintro xs last ⟨⟨le',m',eq,firstTr,mid,mem',x,reply,held,remaining⟩,budget,extra⟩
    have more := count_events extra
    change Budget _ _ _ ((logical isAnd).steps.val 32) ((logical isAnd).space.peak.val 32)
      ((logical isAnd).space.retained.val 32) at budget
    rw [time,peak,kept] at budget
    refine ⟨?_,budget, Nat.le_trans more (Nat.le_of_eq cap)⟩
    obtain ⟨raw,fit,rfl,rfl,valid,rfl,_⟩ := reply
    have same := held.unique (y := convertInt .s32 raw) ⟨valid,PTree.gss _ _ _⟩
    subst x
    split at remaining
    · rename_i needed
      obtain ⟨_,_,_,y,_,⟨bits,range,rfl,rfl,valid',rfl,_⟩,saved,trEq,rfl⟩ := remaining
      have same' := saved.unique (y := convertInt .s32 bits) ⟨valid',PTree.gss _ _ _⟩
      subst y
      refine ⟨_,Logic.truth (convertInt .s32 bits),eq,
        ⟨by unfold Logic.truth; split <;> decide,PTree.gss _ _ _⟩,?_⟩
      rw [trEq]
      cases isAnd
      · exact .orRead raw bits fit needed range
      · exact .andRead raw bits fit needed range
    · rename_i absent
      obtain ⟨trEq,rfl,rfl⟩ := remaining
      refine ⟨_,Logic.skipped isAnd,eq,⟨by cases isAnd <;> decide,PTree.gss _ _ _⟩,?_⟩
      rw [trEq]
      cases isAnd
      · exact .orStop raw fit absent
      · exact .andStop raw fit (Decidable.of_not_not absent)
  · rintro _ _ _ _ ⟨_,_,_,rfl,_⟩ _ _
    exact ⟨(),rfl,second,num⟩


/-- -1 || data never reaches the volatile variable. All three result
slots may coincide because the left result is consumed before the write. -/
def alwaysTrue := certifyShortCircuitIn (resources := sourceResources) false (ctx 0) rules
  (lc := (ctx 0).store) (rc := (ctx 1).store)
  (tempId 4) (tempId 4) (tempId 4) (size := size) (fun _ => tick) fallback readData
  (by rintro _ _ _ _ _ _ ⟨_,_,_,rfl⟩; exact ⟨-1,by decide,PTree.gss _ _ _⟩)
  (Volatile.delivers Unit .s32 (tempId 1) (tempId 4) Ptrofs.zero)

theorem no_global_needed (xi : ExternalCalls) (g : genv) (f : function) (c : cont)
    (e : env) (le : temp_env) (m : mem) :
    let start := state.State f alwaysTrue.code c e le m
    Total xi g start fun xs last =>
      last = .State f .Sskip c e (Logic.save (tempId 4) 1 le) m ∧
      events xs = E0 ∧ Budget start xs last 9 0 0 := by
  intro start
  apply Total.weaken (alwaysTrue.guarantees () xi g f c e le m
    ⟨by intro _ _ _ bad; contradiction,?_⟩)
  · rintro xs last ⟨⟨_,_,eq,_,_,_,x,⟨quiet,eqMem,_,rfl⟩,held,rest⟩,budget,_⟩
    have same := held.unique (y := -1) ⟨by decide,PTree.gss _ _ _⟩
    subst x
    rw [ite_eq_right (by decide)] at rest
    obtain ⟨trEq,after,rfl⟩ := rest
    rw [after,eqMem] at eq
    refine ⟨eq.trans ?_,trEq.trans quiet,budget⟩
    exact congrArg (fun l => state.State f .Sskip c e l m)
      (PTree.set2 (tempId 4) le (intValue .s32 (-1)) (intValue .s32 1))
  · rintro _ _ _ x ⟨_,_,_,rfl⟩ held needed
    have same := held.unique (y := -1) ⟨by decide,PTree.gss _ _ _⟩
    rw [same] at needed
    exact False.elim ((by decide : ¬ Logic.needed false (-1)) needed)

theorem skip_exact (xi : ExternalCalls) (g : genv) (f : function) (c : cont)
    (e : env) (le : temp_env) (m : mem) :
    Silent xi g 5 (.State f alwaysTrue.code c e le m)
      (.State f .Sskip c e (Logic.save (tempId 4) 1 le) m) := by
  let le' := PTree.set (tempId 4) (intValue .s32 (-1)) le
  have lhs := integerLiteral_exact (ge := g) (e := e) (m := m) (le := le) .s32 (-1)
  have read : ExactValue g e le' m (.Etempvar (tempId 4) (intType .s32)) (intValue .s32 (-1)) :=
    temp_exact _ (PTree.gss _ _ _)
  have one := integerLiteral_exact (ge := g) (e := e) (m := m) (le := le') .s32 1
  refine .next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl
    (.next (lhs.step_set xi f (tempId 4) _) rfl
      (.next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl
        (.next (read.step_if rfl (by decide) xi f _ _ c) rfl ?_)))
  rw [ite_eq_left (by decide)]
  refine .next (one.step_set xi f (tempId 4) c) rfl ?_
  have same : PTree.set (tempId 4) (intValue .s32 1) le' = Logic.save (tempId 4) 1 le :=
    PTree.set2 (tempId 4) le (intValue .s32 (-1)) (intValue .s32 1)
  rw [same]
  exact .done _

end Examples.NativeVolatile
