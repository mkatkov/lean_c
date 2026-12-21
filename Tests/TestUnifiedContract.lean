import Lean.Elab.Command
import LeanC.Library
import LeanC.Contracts
import Tests.TestContractRegistry
import Tests.TestUnifiedTable
import Examples.SourceCall

/-! Integration checks at the expression, return and program boundaries. -/
-- The family-specific examples use local models but should remain
-- usable without the CompCert semantics or the C printer.
open Lean in
run_cmd do
  for mod in (← getEnv).header.moduleNames do
    if Name.isPrefixOf `CompCert4Lean mod || Name.isPrefixOf `LeanC.Printer mod then
      throwError "Source construction imports {mod}"

namespace TestUnifiedContract
open LeanC LeanC.Clight LeanC.Contracts

namespace Scalar
open TestContractRegistry.Narrowing LeanC.Contracts.Scalar CExpr.ComputesScalar
open Examples.CopyIndex (leafCounts countLaw)

abbrev base := CExpr.constantLimits [byte.type]

/-- A context with enough room for the parameter read can still reject
the activation. The semantic clauses are unchanged. -/
theorem return_limit :
    let ctx := base.requiring (fun w m => ∀ n, w.val n ≤ 1 ∧ m.val n ≤ 0)
    CExpr.VerifiedScalar (ds := [byte]) ctx spec body ∧
      ¬ CFunc.VerifiedParameters (ds := [byte]) ctx spec body := by
  intro ctx
  have h := verified.expression
  refine ⟨⟨h.domain,⟨h.checked.toHolds,⟨h.checked.accepted,?_⟩,h.checked.additional⟩⟩,?_⟩
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · exact fun bad => (by decide : ¬ 2 ≤ 1) (bad.accepted.2 0).1

/-- The extension charges the return, independently of work and cells. -/
theorem count_limit (cap : Nat) :
    CFunc.VerifiedParameters (ds := [byte]) (base.limiting leafCounts countLaw ⟨cap⟩)
      spec body ↔ 1 ≤ cap := by
  constructor
  · exact fun h => h.additional.2
  · intro h
    refine ⟨⟨verified.expression.domain,CContext.satisfies_limiting_iff _ _ _ |>.mpr
      ⟨verified.expression.checked,Nat.zero_le _⟩⟩,verified.accepted,
      ⟨verified.additional,h⟩,verified.bounds⟩

theorem rejects_zero :
    ¬ CFunc.VerifiedParameters (ds := [byte]) base
      (spec.extend (fun runs => ∃ a, runs a ∧ a.result = (0 : Int))) body := by
  intro h
  obtain ⟨base,_,run,zero⟩ := CFunc.VerifiedParameters.extend_iff.mp h
  exact base.checked.ensures _ run zero

/-- Publish a second contract for the same definition with just the
hereditary extension. The caller can carry this entire list. -/
def stableSpec := {spec with extensions := [deterministic]}

theorem stablePublished : Published registry 0 stableSpec := by
  have paid := verified.prepared
  refine CFunc.VerifiedParameters.publish (ds := [byte]) (p := registry) (slot := 0)
    (b := body) (ctx := base) (c := stableSpec) ?_ rfl
  refine CFunc.VerifiedParameters.ofPrepared paid
    {verified.checked.toHolds with extensions := ?_}
  intro q hq
  obtain rfl := List.mem_singleton.mp hq
  exact verified.checked.extensions _ (.head _)

def args := narrowed 257 (by decide)
def pick := fun i : Unit => (⟨scalarOperands (ds := [byte]) args i,
  by change (1 : Int) ≠ 0; decide⟩ : Subtype positive)

def call := applyParametersAt (p := registry) 0 body admitted args pick

theorem call_limits (t m : Nat) :
    CExpr.VerifiedCall (p := registry) (b := body) (ready := admitted) (slot := 0)
      stableSpec args rfl pick (fun _ => rfl) (fun _ => t) (fun _ => m) ↔
    4 ≤ t ∧ 1 ≤ m := by
  apply Iff.trans (call_iff (b := body) (ready := admitted) args rfl stablePublished
    (fun | ⟨0,_⟩ => trivial) pick (fun _ => rfl) _ _)
  constructor
  · exact fun h => h.2.2.1 0
  · intro ok
    refine ⟨call.prepare.accounted,.derive trivial,fun _ => ok,?_⟩
    intro q hq
    obtain rfl := List.mem_singleton.mp hq
    exact selected.2.2.2.1

/-- Publishing an existential clause on the callee does not establish it
on a restricted call, even with an arbitrary budget. -/
theorem rejects_restricted_clause (time memory : Nat → Nat) :
    ¬ CExpr.VerifiedCall (p := registry) (b := body) (ready := admitted) (slot := 0)
      spec args rfl pick (fun _ => rfl) time memory :=
  fun h => selected.2.2.2.2 (h.checked.extensions returnsTwo (.tail _ (.head _)))

/-- The caller fits the model's stated price of one dispatch, but the
model assigns zero to a body with one return. No larger cap fixes it. -/
theorem underpriced (cap : Nat) (enough : 1 ≤ cap) :
    let ctx := scope.limiting leafCounts countLaw ⟨cap⟩
    let actual := narrowedIn ctx 257 (by decide)
    let pick := fun i : Unit => (⟨scalarOperands (ds := [byte]) actual i,
      by change (1 : Int) ≠ 0; decide⟩ : Subtype positive)
    let term := applyParametersAt (p := registry) 0 body admitted actual pick
    CExpr.ResourceProof ctx term.expression ∧
      ¬ CExpr.VerifiedCall (p := registry) (b := body) (ready := admitted) (slot := 0)
        stableSpec actual rfl pick (fun _ => rfl) (fun _ => 4) (fun _ => 1) := by
  intro ctx actual pick term
  refine ⟨.derive trivial ⟨trivial,enough⟩,fun h => ?_⟩
  exact (by decide : ¬ 1 ≤ 0) h.accounted.2.2

end Scalar

namespace Table
open LeanC.Native.Static TestUnifiedTable TestContractCore.Example Examples.CopyIndex

theorem exact_slot :
    CFunc.VerifiedSteps.Published registry 0 (constantContext []) (lift spec) :=
  (CFunc.VerifiedSteps.published_iff (p := registry) (slot := 0) (b := twice)
    (ready := twice_ready.admitted) rfl).mpr ((table_iff _ _ _).mp writer.valid)

theorem no_single_write :
    ¬ CFunc.VerifiedSteps (constantContext []) ((lift spec).extend
      (fun runs => ∀ r, runs r → r.history.length ≤ 1)) twice := by
  intro h
  obtain ⟨base,cap⟩ := CFunc.VerifiedSteps.extend_iff.mp h
  obtain ⟨s,ok⟩ := base.domain
  exact (by decide : ¬ 2 ≤ 1) (cap _ ⟨s,ok,rfl⟩)

end Table
end TestUnifiedContract
