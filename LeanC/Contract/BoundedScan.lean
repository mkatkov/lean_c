import LeanC.BoundedScan

/-!
Lift a read-only probe contract to a bounded early-exit traversal.
The source family supplies the actual probe behavior and proves its
contract for the same term. No loop syntax or target interpreter is
needed to compose the contracts.
-/
namespace LeanC.BoundedScan
open Contracts CExpr

variable {n : Nat} {S A : Type} {scope : List Type} {β : Type} [IsCType β]
    (e : CExpr (ScopedDraft scope) β)
    (inv : S → Nat → Prop) (probe : S → Fin n → Option A)

abbrev Probes (n : Nat) (S A : Type) := Behavior (Fin n) (Option A) S Unit
abbrev Traversals (n : Nat) (S A : Type) := Behavior Unit (Option (Fin n × A)) S (List Nat)

/-- A probe may have a precondition at the current position. It
determines its answer without changing the observable state. -/
def probeSpec : Contract (Fin n) (Option A) S Empty Unit where
  requires i s := inv s i.val
  ensures i s x t := x = probe s i ∧ t = s
  modifies _ _ _ := False
  history _ := True
  time := (e.resource work).val
  memory := (e.resource scratch).val

def traversalSpec : Contract Unit (Option (Fin n × A)) S Empty (List Nat) where
  requires _ s := inv s 0
  ensures _ s r t := First (probe s) 0 r ∧ t = s
  modifies _ _ _ := False
  history x := x.history = List.range (stop x.result) ∧ x.history.length ≤ n
  time := (scanWork e).val
  memory := (scanCells e).val

/-- Quantify over the observations made by the actual probe relation.
Answers outside the visited prefix are unconstrained. -/
def traversals (body : Probes n S A) : Traversals n S A := fun x =>
  inv x.initial 0 ∧ x.final = x.initial ∧
  ∃ q, Visits q 0 x.result x.history ∧
    ∀ j : Fin n, j.val ∈ x.history → body ⟨j,x.initial,q j,x.initial,()⟩

variable {e inv probe} {ctx : ScopedDraft scope} {body : Probes n S A}

/-- The source rule includes both subterm and whole-loop admission.
When n is zero, no standalone certificate for an unreachable probe is
required. An arbitrary extension on the loop can be added with
CContext.satisfies_extend_iff. -/
theorem construct
    (step : 0 < n → CContext.Satisfies ctx (probeSpec e inv probe) (fun _ _ => False)
      body (e.resource work) (e.resource scratch) (e.operationCharges none))
    (preserve : ∀ s (j : Fin n), inv s j.val → probe s j = none → inv s (j.val+1))
    (accepted : ctx.requiresCost (scanWork e) (scanCells e))
    (additional : ctx.requiresResources (charges e n)) :
    Admitted ctx e n ∧
    CContext.Satisfies ctx (traversalSpec e inv probe) (fun _ _ => False)
      (traversals inv body) (scanWork e) (scanCells e) (charges e n) := by
  refine ⟨⟨fun pos => (CContext.satisfies_expr_iff.mp (step pos)).1,accepted,additional⟩,
    ⟨⟨?_,fun _ h => h.1,?_,fun _ _ _ h => h.elim,?_,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,
      by intro _ h; cases h⟩,accepted,additional⟩⟩
  · intro _ s start
    have v := complete (probe s)
    refine ⟨⟨(),s,_,s,_⟩,⟨start,rfl,probe s,v,?_⟩,rfl,rfl⟩
    intro j visited
    have here := v.invariant (inv s) start (preserve s) j visited
    have cert := step (Nat.zero_lt_of_lt j.isLt)
    obtain ⟨⟨i,t,x,u,⟨⟩⟩,run,rfl,rfl⟩ := cert.covers j s here
    have post := cert.ensures _ run
    change x = probe t i ∧ u = t at post
    obtain ⟨rfl,rfl⟩ := post
    exact run
  · rintro x ⟨_,same,q,v,actual⟩
    have mapped := v.map id (probe x.initial) (by
      intro j hj
      have post := (step (Nat.zero_lt_of_lt j.isLt)).ensures _ (actual j hj)
      simpa using post.1.symm)
    have eq : x.result.map (Prod.map id id) = x.result := by cases x.result <;> rfl
    rw [eq] at mapped
    exact ⟨mapped.spec.2.1,same⟩
  · rintro x ⟨_,_,q,v,_⟩
    refine ⟨?_,v.count.2⟩
    simpa only [Nat.sub_zero,List.range_eq_range'] using v.spec.2.2.2.2

end LeanC.BoundedScan
