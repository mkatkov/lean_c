import LeanC.CostSpec
import LeanC.Complexity.Lattice

/-! What does the growth proof actually classify? -/
namespace Tests.ComplexityAudit
open LeanC

/-- A valid envelope on one axis cannot be published on the other. -/
theorem axes_match :
    Nonempty (CostSpec StepCost .time TimeComplexity_O1 ⟨g1⟩) ∧
    Nonempty (CostSpec CellCost .memory MemoryComplexity_O1 ⟨g1⟩) ∧
    ¬ Nonempty (CostSpec StepCost .memory MemoryComplexity_O1 ⟨g1⟩) ∧
    ¬ Nonempty (CostSpec CellCost .time TimeComplexity_O1 ⟨g1⟩) ∧
    ¬ SourceRequirement.memory MemoryComplexity_O1 ⟨g1⟩ ⟨gpoly 1⟩ ∧
    ¬ SourceRequirement.time TimeComplexity_O1 ⟨gpoly 1⟩ ⟨g1⟩ :=
  ⟨⟨⟨g1,rfl,BigO.refl g1⟩⟩, ⟨⟨g1,rfl,BigO.refl g1⟩⟩,
    fun ⟨h⟩ => h.toCostInClass, fun ⟨h⟩ => h.toCostInClass,
    not_bigO_poly_le_one (k := 1) (by decide), not_bigO_poly_le_one (k := 1) (by decide)⟩

/-- An unnamed finite envelope also needs the correct resource axis. -/
theorem qualitative_axes_match :
    costInHalts StepCost ⟨g1⟩ ∧ costInBounded CellCost ⟨g1⟩ ∧
    ¬ costInHalts CellCost ⟨g1⟩ ∧ ¬ costInBounded StepCost ⟨g1⟩ :=
  ⟨every_cost_finite g1, every_cost_finite g1, fun h => h, fun h => h⟩

/-- An open extension claims to be equal to log, although its
representative is constant. -/
inductive Sample where | mk
instance : CComplexity .time Sample where isComplexity := True
instance : HasQuantRep .time Sample where rep := g1
instance : CComplexityRelationship .time Sample where
  minimalStrictlySmaller := []
  minimalStrictlyLarger := []
  equalTo := [TimeComplexity_log]

/-- Even if membership and a different equality are true, the declared
equality with log is false. -/
theorem declared_edge_checked :
    can_insert_quant_memberships_to_list (axis := .time) Sample [TimeComplexity_log] ∧
    QuantLE (axis := .time) TimeComplexity_O1 Sample ∧
    QuantLE (axis := .time) Sample TimeComplexity_O1 ∧
    ¬ can_insert_quant_sound_equal (axis := .time) Sample TimeComplexity_O1
      [TimeComplexity_log] := by
  refine ⟨⟨(by intro _ h; cases h), (by intro _ h; cases h), fun _ h => h⟩,
    BigO.refl g1, BigO.refl g1, ?_⟩
  intro h
  exact not_bigO_log_le_one (h.1.2 (TimeComplexity_log, glog) (.head _)).2

/-- A valid named lower edge must not hide a second, non-strict one. -/
inductive Extra where | mk
instance : CComplexity .time Extra where isComplexity := True
instance : HasQuantRep .time Extra where rep := glog
instance : CComplexityRelationship .time Extra where
  minimalStrictlySmaller := [TimeComplexity_O1, TimeComplexity_log]
  minimalStrictlyLarger := [TimeComplexity_poly 2]
  equalTo := []

theorem every_strict_edge_checked :
    ¬ can_insert_quant_sound_between (axis := .time) TimeComplexity_O1 Extra
      (TimeComplexity_poly 2) [TimeComplexity_O1, TimeComplexity_log, TimeComplexity_poly 2] := by
  intro h
  exact (h.1.2 (TimeComplexity_log, glog) (.tail _ (.head _))).2 (BigO.refl glog)

/-- Several upper edges are legal when each has a strictness proof. -/
inductive Multiple where | mk
instance : CComplexity .time Multiple where isComplexity := True
instance : HasQuantRep .time Multiple where rep := glog
instance : CComplexityRelationship .time Multiple where
  minimalStrictlySmaller := [TimeComplexity_O1]
  minimalStrictlyLarger := [TimeComplexity_poly 2, TimeComplexity_poly 3]
  equalTo := []

def known : List Type := [TimeComplexity_O1, TimeComplexity_poly 2, TimeComplexity_poly 3]

theorem multiple_checked :
    can_insert_quant_sound_between (axis := .time) TimeComplexity_O1 Multiple
      (TimeComplexity_poly 2) known := by
  refine ⟨QuantEdges.singleton strict_o1_log_time, ⟨.head _, ?_⟩, rfl, ?_, ?_, ?_⟩
  · intro e he
    cases he with
    | head => exact strict_log_poly_time (k := 2) (by decide)
    | tail _ h =>
      cases h with
      | head => exact strict_log_poly_time (k := 3) (by decide)
      | tail _ h => cases h
  · intro e he
    cases he with
    | head => exact .head _
    | tail _ h => cases h
  · exact fun _ h => .tail _ h
  · intro _ h
    cases h

/-- Forgetting to the qualitative ceiling cannot discharge a pair of
quantitative successors, even when both edges are true. -/
theorem qualitative_ceiling_checked :
    ¬ can_insert_quant_sound_below_qual (axis := .time) TimeComplexity_O1 Multiple known := by
  intro h
  have he : 2 = 1 := congrArg List.length h.2.1
  contradiction

theorem tag_distinction :
    QuantLE (axis := .time) (TimeComplexity_poly 0) TimeComplexity_O1 ∧
    ¬ ComplexityLE (TimeComplexity_poly 0) TimeComplexity_O1 :=
  ⟨quant_poly0_le_o1,complexityLE_poly0_not_o1⟩

/-- At any fixed size and any work cap, a constant complexity requirement
alone permits an over-budget function. A pointwise cap excludes it. -/
theorem complexity_does_not_imply_cap (n cap : Nat) :
    ∃ t : StepCost, SourceRequirement.time TimeComplexity_O1 t (CResource.zero : CellCost) ∧
      ¬ t.val n ≤ cap := by
  refine ⟨⟨fun _ => cap+1⟩, BigO.const_le_one _ (K := cap+1) (fun _ => Nat.le_refl _), ?_⟩
  exact Nat.not_succ_le_self cap
end Tests.ComplexityAudit
