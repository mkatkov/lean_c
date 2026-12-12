import LeanC.Native.ResourceStore
import LeanC.Native.Control
import LeanC.Native.ScalarExpr
import LeanC.Native.LocalAddress

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (Z)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open LeanC.Clight LeanC.Clight.IntegerModel

/-- Execution-level meaning of a pure expression, including the final
assignment and all intermediate tests. -/
structure Pure (start : state) (n : Nat) (finish : state) (xs : History) (last : state) : Prop where
  result : last = finish
  length : xs.length = n
  silent : events xs = E0
  unchanged : ∀ x ∈ xs, memoryOf x.2 = memoryOf start
  budget : Budget start xs last n 0 0

variable {xi : ExternalCalls} {ge : genv} {s t : state} {n : Nat}

theorem pure_steps (run : Silent xi ge n s t) : Total xi ge s (Pure s n t) := by
  induction run with
  | done s =>
    exact .done ⟨rfl, rfl, rfl, by simp, Nat.le_refl _, by simp, Extra.same _⟩
  | @next s mid finish n step same _ ih =>
    refine .step ⟨_, _, (step _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr next actual
    obtain ⟨rfl,rfl⟩ := (step _ _).mp actual
    apply ih.weaken
    intro xs last h
    have kept : ∀ x ∈ (E0,next)::xs, memoryOf x.2 = memoryOf s := by
      intro x hx
      rcases List.mem_cons.mp hx with rfl | later
      · exact same
      · exact (h.unchanged x later).trans same
    have count : ((E0,next)::xs).length = n+1 := congrArg Nat.succ h.length
    refine ⟨h.result, count, ?_, kept, Nat.le_of_eq count, ?_, ?_⟩
    · exact h.silent
    · intro x hx
      rw [kept x hx]
      exact Extra.same _
    · rw [← same]
      exact h.budget.exit

variable {Γ : Type u} [CContext Γ] {sz : CIntSize} {sg : Bool}
  {a : CExpr Γ (CIntType sz sg)} {ctrl : Control a} {x : Int} {b : IntegerBindings}

/-- A logical operation can require two tests to produce a canonical
boolean. The syntax envelope counts the operation just once. -/
theorem tests_bound (run : Control.EvalIn b ctrl x n) (size : Nat) :
    n ≤ 2 * exprTimeFn a size := by
  induction run with
  | i32 | integer => exact Nat.zero_le _
  | @yes _ _ _ _ g l r _ _ _ _ _ _ _ _ _ _ _ _ _ =>
    have h : exprTimeFn l size ≤ Nat.max (exprTimeFn l size) (exprTimeFn r size) := Nat.le_max_left _ _
    simp only [exprTimeFn]; omega
  | @no _ _ _ _ g l r _ _ _ _ _ _ _ _ _ _ _ =>
    have h : exprTimeFn r size ≤ Nat.max (exprTimeFn l size) (exprTimeFn r size) := Nat.le_max_right _ _
    simp only [exprTimeFn]; omega
  | _ => simp only [exprTimeFn] <;> omega

/-- A single transition with no newly live bytes. Existing bytes may change. -/
def oneStepCosts : RStore [StepCost, Storage] :=
  costs ⟨fun _ => 1⟩ CResource.zero CResource.zero

abbrev pureCosts := oneStepCosts

/-- Count the largest number of tests in the emitted control tree.
An integer leaf requires no tests even when it contains arithmetic. -/
def maxTests {sz sg} {a : CExpr Γ (CIntType sz sg)} (p : Control a) : Nat :=
  match sz, sg, a, p with
  | _, _, _, .leaf _ => 0
  | _, _, _, @Control.integer _ _ _kind _t => 0
  | _, _, _, .cast _ p => maxTests p
  | _, _, _, .tern c t f _ => maxTests c + (max (maxTests t) (maxTests f) + 1)
  | _, _, _, .land l r | _, _, _, .lor l r => maxTests l + (maxTests r + 2)

theorem maxTests_sound (run : Control.EvalIn b ctrl x n) : n ≤ maxTests ctrl := by
  induction run with
  | i32 | integer => exact Nat.zero_le _
  | cast _ _ ih => exact ih
  | yes _ _ _ guard arm =>
    rw [maxTests]
    exact Nat.add_le_add guard (Nat.succ_le_succ (Nat.le_trans arm (Nat.le_max_left _ _)))
  | no _ _ guard arm =>
    rw [maxTests]
    exact Nat.add_le_add guard (Nat.succ_le_succ (Nat.le_trans arm (Nat.le_max_right _ _)))
  | andSkip | orSkip | andRight | orRight => rw [maxTests]; omega

def controlCosts (p : Control a) : RStore [StepCost, Storage] :=
  costs ⟨fun _ => maxTests p + 1⟩ CResource.zero CResource.zero

/-- The final transition consumes the selected value. It may also load an
array element at that index, without a separate temporary for the index. -/
theorem consume_resources (run : Control.EvalIn b ctrl x n) {start finish : state}
    (silent : Silent xi ge (n+1) start finish) (size : Nat) :
    standard.Guarantees (controlCosts ctrl) size xi ge start (Pure start (n+1) finish) :=
  (pure_steps silent).weaken fun _ _ h =>
    ⟨h, standard_iff.mpr (h.budget.relax (Nat.succ_le_succ (maxTests_sound run))
      (Nat.le_refl _) (Nat.le_refl _))⟩

theorem control_resources (run : Control.EvalIn b ctrl x n) {dst : ident}
    (fresh : Control.FreshFor dst b) {le : temp_env} (init : IntegerMatches b le)
    (size : Nat) (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (m : mem) :
    let start := state.State fn (ctrl.certify dst).val k e le m
    let finish := state.State fn .Sskip k e (PTree.set dst (intValue (.ofCType sz sg) x) le) m
    standard.Guarantees (controlCosts ctrl) size xi ge start (Pure start (n+1) finish) := by
  have result := (ctrl.certify dst).property.executeIn run fresh init
  exact consume_resources run (result.2.2.2 xi ge fn k e m) size

theorem value_resources {le : temp_env} {e : env} {m : mem} {code : expr} {v : val}
    (run : ExactValue ge e le m code v) (size : Nat) (xi : ExternalCalls) (fn : function) (dst : ident) (k : cont) :
    let start := state.State fn (.Sset dst code) k e le m
    standard.Guarantees pureCosts size xi ge start (Pure start 1 (.State fn .Sskip k e (PTree.set dst v le) m)) :=
  (pure_steps (.next (run.step_set xi fn dst k) rfl (.done _))).weaken
    fun _ _ h => ⟨h, standard_iff.mpr h.budget⟩

variable {d : ScalarDecl} {Input : Type v} {bindings : Input → IntegerBindings} {value : Input → d.Value}

/-- The result value and cost refer to the very same evaluation. One
Clight step can evaluate a whole pure expression tree. -/
theorem scalar_resources {source : CExpr Γ d.type} {code : expr}
    (cert : ScalarExprCorrect d source bindings value code) (i : Input) :
    ∃ v, ScalarResult d (d.observe (value i)) v ∧
      ∀ {le}, IntegerMatches (bindings i) le → ∀ ge e m size xi fn dst k,
        let start := state.State fn (.Sset dst code) k e le m
        standard.Guarantees pureCosts size xi ge start (Pure start 1 (.State fn .Sskip k e (PTree.set dst v le) m)) := by
  obtain ⟨v, result, eval⟩ := (cert.evaluate i).result
  exact ⟨v, result, fun init ge e m => value_resources (eval init ge e m)⟩

end LeanC.Native.Resource
