import LeanC.Native.CertifiedExpression

namespace LeanC

/-- In the repository's natural-valued BigO, the comparison is at
least one. A finite prefix can therefore be included in the multiplier.
This keeps a complexity theorem useful even for bounded input sizes. -/
theorem BigO.uniform {f g : Nat → Nat} (growth : BigO f g) :
    ∃ c, ∀ n, f n ≤ c * max (g n) 1 := by
  obtain ⟨k,N,large⟩ := growth
  have initial : ∀ m : Nat, ∃ bound, ∀ n < m, f n ≤ bound := by
    intro m
    induction m with
    | zero => exact ⟨0, by intros; omega⟩
    | succ m ih =>
      obtain ⟨b,below⟩ := ih
      refine ⟨max b (f m),fun n hn => ?_⟩
      rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hn) with h | rfl
      · exact Nat.le_trans (below n h) (Nat.le_max_left _ _)
      · exact Nat.le_max_right _ _
  obtain ⟨b,small⟩ := initial N
  refine ⟨max k b,fun n => ?_⟩
  by_cases hn : N ≤ n
  · exact Nat.le_trans (large n hn) (Nat.mul_le_mul_right _ (Nat.le_max_left _ _))
  calc
    f n ≤ b := small n (by omega)
    _ ≤ max k b := Nat.le_max_right _ _
    _ = max k b * 1 := (Nat.mul_one _).symm
    _ ≤ _ := Nat.mul_le_mul_left _ (Nat.le_max_right _ _)

namespace Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {g : genv} {s t : state} {xs : History}

/-- The endpoint is part of a nonempty recorded history. In a
zero-step execution the entry and exit memories coincide. -/
theorem Actual.endpoint (run : Actual xi g s xs t) :
    s = t ∨ ∃ tr, (tr,t) ∈ xs := by
  induction xs generalizing s with
  | nil => exact .inl run
  | cons x rest ih =>
    obtain ⟨tr,mid⟩ := x
    rcases ih run.2 with rfl | ⟨ev,mem⟩
    · exact .inr ⟨tr,.head _⟩
    · exact .inr ⟨ev,.tail _ mem⟩

theorem Budget.exit_le_peak {steps peak retained : Nat}
    (h : Budget s xs t steps peak retained) (run : Actual xi g s xs t) :
    Extra (memoryOf s) (memoryOf t) peak := by
  rcases run.endpoint with rfl | ⟨tr,mem⟩
  · exact fun ys unique live => Nat.le_trans (Extra.same _ ys unique live) (Nat.zero_le _)
  · exact h.space (tr,t) mem

variable {T M : Type} [HasQuantRep .time T] [HasQuantRep .memory M]

/-- Both factors are independent of the inputs, environment and call
outcomes. A space class for peak bytes also bounds actual retention. -/
theorem Budget.complexity {time : StepCost} {space : Storage}
    (steps : CostSpec StepCost .time T time) (bytes : CostSpec Storage .memory M space) :
    ∃ kt km : Nat, ∀ n xi g s xs t, Actual xi g s xs t →
      Budget s xs t (time.val n) (space.peak.val n) (space.retained.val n) →
      let peak := km * max (HasQuantRep.rep (axis := .memory) (α := M) n) 1
      Budget s xs t (kt * max (HasQuantRep.rep (axis := .time) (α := T) n) 1) peak peak := by
  obtain ⟨kt,timeBound⟩ := BigO.uniform steps.toCostInClass
  obtain ⟨km,spaceBound⟩ := BigO.uniform bytes.toCostInClass
  refine ⟨kt,km,?_⟩
  intro n xi g s xs t run h
  have peak : Budget s xs t (time.val n) (space.peak.val n) (space.peak.val n) :=
    ⟨h.time,h.space,h.exit_le_peak run⟩
  exact peak.relax (timeBound n) (spaceBound n) (spaceBound n)

/-- A context extension can use any growth function. The projection
must bound the quantity measured on the same history. Other slots
need neither a projection nor a numeric interpretation. -/
theorem Rules.measure_bound {Rs : List Type} {R : Type} {rules : Rules Rs} {values : RStore Rs}
    (slot : ResMem Rs R) (project : R → Nat → Nat) (measure : state → History → state → Nat)
    (sound : ∀ n s xs t, rules.At slot (values.get slot) n s xs t →
      measure s xs t ≤ project (values.get slot) n)
    {rep : Nat → Nat} (growth : BigO (project (values.get slot)) rep) :
    ∃ k, ∀ n s xs t, rules.Holds values n s xs t →
      measure s xs t ≤ k * max (rep n) 1 := by
  obtain ⟨k,bound⟩ := growth.uniform
  exact ⟨k,fun n s xs t h => Nat.le_trans (sound n s xs t (Rules.get h slot)) (bound n)⟩

namespace Certified
variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {extras : Rules ctx.rs} {size : I → Nat}
    {α : Type} [IsCType α] {source : CExpr (ScopedDraft scope) α}
    {correct : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (c : Certified ctx extras source correct size pre post)

/-- Transfer classes on the derived expression bounds to all admitted
Clight executions. Keep the precise bounds and context guarantees too. -/
theorem complexity (steps : CostSpec StepCost .time T c.time)
    (bytes : CostSpec Storage .memory M c.space) :
    ∃ kt km : Nat, ∀ i xi g fn k e le m, pre i xi g e le m →
      let start := state.State fn c.code k e le m
      let n := size i
      let peak := km * max (HasQuantRep.rep (axis := .memory) (α := M) n) 1
      Total xi g start fun xs last =>
        (∃ le' m', last = .State fn .Sskip k e le' m' ∧ post i le m (events xs) le' m') ∧
        Budget start xs last (c.time.val n) (c.space.peak.val n) (c.space.retained.val n) ∧
        extras.Holds ctx.store n start xs last ∧ Actual xi g start xs last ∧
        Budget start xs last (kt * max (HasQuantRep.rep (axis := .time) (α := T) n) 1) peak peak := by
  obtain ⟨kt,km,raise⟩ := Budget.complexity steps bytes
  refine ⟨kt,km,?_⟩
  intro i xi g fn k e le m init
  apply (c.guarantees i xi g fn k e le m init).record.weaken
  rintro xs last ⟨run,result,budget,more⟩
  exact ⟨result,budget,more,run,raise _ _ _ _ _ _ run budget⟩

end Certified
end Native.Resource
end LeanC
