import LeanC.Contract.WriterCost
import LeanC.Contract.Procedure

/-! An invocation inherits linear work and constant scratch from its
children. Additional context requirements still use the general
`Invocation.compose` rule with their own admission proofs. -/
namespace LeanC.Procedure
open LeanC.RecordClient (requirement)

variable {route : Route}

namespace Pair
def linear (p : Pair route) (_ : Nat) : p.Local :=
  (ScopedDraft.empty (p.globals ++ RecordClient.formals)).requiring requirement

variable {a b : Procedure} (p : Pair route)

/-- The same class is preserved under composition. The overhead in
`Pair.cost` covers the calls, return and live parameters. -/
theorem composed (left : requirement a.work a.cells) (right : requirement b.work b.cells) :
    requirement (p.body a b).work (p.body a b).cells := by
  have overhead : requirement ⟨fun _ => p.overhead⟩ ⟨fun _ => 0⟩ :=
    ⟨⟨p.overhead,0,fun _ _ => Nat.le_mul_of_pos_right p.overhead (Nat.le_max_right _ _)⟩,
     BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)⟩
  apply SourceRequirement.downward
    (SourceRequirement.keeping 3
      (SourceRequirement.sequence (SourceRequirement.sequence left right) overhead))
  intro n
  change _ ≤ a.work.val n + b.work.val n + p.overhead ∧
    _ ≤ max (max (a.cells.val n) (b.cells.val n)) 0 + 3
  have := p.cost a b n
  omega

theorem accepted (ok : requirement (p.body a b).work (p.body a b).cells) :
    p.Admitted a b (linear p) := by
  refine ⟨fun _ => .derive ⟨trivial,?_⟩ trivial,fun _ => .derive ⟨trivial,?_⟩ trivial,
    fun _ => trivial,fun _ _ => trivial,
    fun _ => ⟨⟨trivial,?_⟩,⟨trivial,ok⟩⟩,fun _ _ => ⟨trivial,trivial⟩,fun _ => trivial⟩
  · apply SourceRequirement.downward ok
    intro n
    rw [(p.cost a b n).1,(p.cost a b n).2]
    change ((Pair.call p.first a p.before).resource CExpr.work).val n ≤ _ ∧
      ((Pair.call p.first a p.before).resource CExpr.scratch).val n ≤ _
    unfold overhead
    have := Pair.call_cost p.first a p.before n
    omega
  · apply SourceRequirement.downward ok
    intro n
    rw [(p.cost a b n).1,(p.cost a b n).2]
    change ((Pair.call p.second b p.after).resource CExpr.work).val n ≤ _ ∧
      ((Pair.call p.second b p.after).resource CExpr.scratch).val n ≤ _
    unfold overhead
    have := Pair.call_cost p.second b p.after n
    omega
  · apply SourceRequirement.downward ok
    exact fun n => ⟨Nat.le_succ _,Nat.le_add_right _ _⟩

end Pair

namespace Invocation
variable {a b : Procedure}

/-- This follows from the admitted family itself, including when a
callee has been published under a stronger resource requirement. -/
theorem complexity (proof : b.Invocation route) : requirement b.work b.cells := by
  induction proof with
  | fill => exact MemoryWriter.complexity .fill
  | record => exact RecordClient.complexity
  | compose _ _ p _ ha hb => exact p.composed ha hb

/-- Construct the caller in the linear-time, constant-space context.
Both callee derivations and their original obligations are retained. -/
def thenLinear (left : a.Invocation route) (right : b.Invocation .count) (p : Pair route) :
    (p.body a b).Invocation .count :=
  .compose left right p (p.accepted (p.composed left.complexity right.complexity))

end Invocation
end LeanC.Procedure
