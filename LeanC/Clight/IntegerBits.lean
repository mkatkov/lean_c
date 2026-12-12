import LeanC.Clight.IntegerModel

namespace LeanC.Clight.IntegerModel

theorem truthInt_range (b : Bool) : InRange .s32 (truthInt b) := by cases b <;> decide

theorem unary_range {op k x z} (defined : unaryAt op k x = some z) :
    InRange (unaryResultKind op k) z := by
  cases op with
  | opposite => exact finish_range defined
  | complement => cases Option.some.inj defined; apply convert_range
  | logicalNot => cases Option.some.inj defined; apply truthInt_range

theorem shift_right_range {k x} (hx : InRange k x) (n : Int) : InRange k (x / shiftScale n) := by
  have hp := scale_pos n
  have one : 1 ≤ shiftScale n := hp
  have lo : lowerBound k ≤ 0 := by cases k <;> decide
  have hi : 0 ≤ lowerBound k + span k := by cases k <;> decide
  have l := Int.mul_le_mul_of_nonpos_left lo one
  have h := Int.mul_le_mul_of_nonneg_left one hi
  rw [Int.mul_one] at l h
  exact ⟨Int.le_ediv_of_mul_le hp (Int.le_trans l hx.1),
    Int.ediv_lt_of_lt_mul hp (Int.lt_of_lt_of_le hx.2 h)⟩

theorem shift_range {op k x n z} (hx : InRange k x) (defined : shiftAt op k x n = some z) :
    InRange k z := by
  unfold shiftAt at defined
  split at defined <;> try contradiction
  cases op with
  | shiftLeft =>
    change (if decide (0 ≤ x) then finishInt k (x * shiftScale n) else none) = some z at defined
    split at defined <;> first | exact finish_range defined | contradiction
  | shiftRight =>
    cases Option.some.inj defined
    change InRange k (Int.fdiv x (shiftScale n))
    rw [Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt (scale_pos n))]
    exact shift_right_range hx n

end LeanC.Clight.IntegerModel
