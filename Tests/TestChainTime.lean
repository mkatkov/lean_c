import Tests.TestTimeBound
import LeanC.Native.StaticConstruction
import Examples.AllocationOperands

/-! Compare the existing LeanC work bound with the Clight transition count
for closed, finite chains of direct returns. No new cost traversal. -/
namespace TestChainTime
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private theorem nat_max (a b : Nat) : Nat.max a b = max a b := rfl

/-- A logical operation can use two target tests for one source operator. -/
theorem tests_le {scope sz sg} {e : CExpr (ScopedDraft scope) (CIntType sz sg)}
    (p : Control e) (size : Nat) : maxTests p ≤ 2 * exprTimeFn e size := by
  induction p with
  | leaf | integer | scalar => exact Nat.zero_le _
  | cast | tern | land | lor => simp only [maxTests,exprTimeFn,nat_max]; omega

theorem float_tests_le {scope fmt} {e : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
    (p : FloatControl fmt e) (size : Nat) : p.testBound ≤ 2 * exprTimeFn e size := by
  induction p with
  | scalar => exact Nat.zero_le _
  | tern guard _ _ _ _ =>
    have := tests_le guard size
    simp only [FloatControl.testBound,exprTimeFn,nat_max]
    omega

variable {α : Type} [IsCType α] {term : CExpr DraftCtx α}
  {body : CFunc.Body.{u} [] term} {depth : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}

/-- The leaf pays for tests and return. Each additional link pays two
source units for six target transitions. -/
theorem overhead (path : body.Chain depth dt dm (@cost)) (size : Nat) :
    body.tests + (2 + 6*depth) < 3 * path.definition.declaredTime size := by
  have tests : body.tests ≤ 2 * exprTimeFn term size := by
    cases body with
    | integer => exact tests_le _ _
    | floating => exact float_tests_le _ _
    | scalar => exact Nat.zero_le _
  rw [(path.costs size).1]
  omega

variable {p : CProgram.{u}} (registry : p.ScalarRegistry)
    (path : body.Chain depth dt dm (@cost))
    (entry : programFindFunc p p.main = some path.definition)
    (signed : body.decl = .integer (.fixed .s32))

include entry signed in
/-- The registry supplies progress and the exit specification. The
constructed source cap T bounds *every* prefix by strictly less than 3T.
This uses the existing execution proof for these linked functions. -/
theorem prefixes (size : Nat) (i : body.inputs) (xi : ExternalCalls)
    {s : state} (init : initial_state registry.linked s) :
    ∀ xs t, Actual xi (globalenv registry.linked) s xs t →
      xs.length < 3 * path.definition.declaredTime size ∧
      (CProgram.ClosedExpressions.Exit body.context
        (CProgram.ScalarRegistry.result path signed i) (body.tests + (2 + 6*depth)) s xs t ∨
        ∃ tr u, step1 xi (globalenv registry.linked) t tr u) := by
  have run := (registry.execution path entry signed body.context i xi init).2
  have all := (TestTimeBound.bounded_iff (body.tests + (2 + 6*depth)) _).mp
    (run.weaken fun _ _ h => ⟨h.2.2.2.2.1.time,⟨_,h.1⟩,h⟩)
  intro xs t actual
  obtain ⟨bound,finish⟩ := all xs t actual
  exact ⟨Nat.lt_of_le_of_lt bound (overhead path size),finish.imp_left And.right⟩

include entry signed in
/-- The reverse check uses the actual linked run. At sufficient depth
two transitions per unit of source work cannot cover even one full run. -/
theorem exceeds_twice (size : Nat) (i : body.inputs) (xi : ExternalCalls)
    (deep : exprTimeFn term size < depth) :
    ∃ s xs t, initial_state registry.linked s ∧
      Actual xi (globalenv registry.linked) s xs t ∧
      (∃ z, final_state t z) ∧ 2 * path.definition.declaredTime size < xs.length := by
  obtain ⟨m,init⟩ := registry.initialized path entry signed
  obtain ⟨_,_,_,_,run⟩ := path.run (registry.links path entry) i xi .Kstop m
  obtain ⟨xs,t,_,actual,post⟩ := (pure_steps run).record.execution
  refine ⟨_,xs,t,init,actual,?_,?_⟩
  · rcases (prefixes registry path entry signed size i xi init xs t actual).2 with done | ⟨_,_,step⟩
    · exact ⟨_,done.1⟩
    · rw [post.result] at step
      cases step
  rw [post.length,(path.costs size).1]
  omega

section
open Examples.BodyAdmission.Registry.Stored

/-- Slot three calls the integer literal at slot two. The derived work
bound is three. The resulting execution cannot fit six transitions. -/
theorem literal_caller (xi : ExternalCalls) :
    let code := scalarEntry.registry.linked
    ∃ s xs t, initial_state code s ∧ Actual xi (globalenv code) s xs t ∧
      (∃ z, final_state t z) ∧ 6 < xs.length ∧ xs.length < 9 := by
  let route := scalarCall.route scalarEntry.ready
  obtain ⟨s,xs,t,init,actual,done,lower⟩ :=
    exceeds_twice scalarEntry.registry route rfl rfl 0 () xi (by decide +kernel)
  have upper := (prefixes scalarEntry.registry route rfl rfl 0 () xi init xs t actual).1
  exact ⟨s,xs,t,init,actual,done,lower,upper⟩
end

end TestChainTime
