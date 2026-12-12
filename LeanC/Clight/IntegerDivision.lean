import LeanC.Clight.IntegerModel

namespace LeanC.Clight.IntegerModel

/-- The two exceptional inputs are tested after usual arithmetic conversions. -/
def DivisionSafe (k : IntKind) (x y : Int) : Prop :=
  y ≠ 0 ∧ (x = lowerBound k → y ≠ -1)

instance (k : IntKind) (x y : Int) : Decidable (DivisionSafe k x y) :=
  inferInstanceAs (Decidable (_ ∧ (_ → _)))

private theorem signed_div_bounds (h x y : Int) (pos : 0 < h)
    (hx : -h ≤ x ∧ x < h) (hy : -h ≤ y ∧ y < h) (nz : y ≠ 0)
    (safe : x = -h → y ≠ -1) :
    (-h ≤ x.tdiv y ∧ x.tdiv y < h) ∧ (-h ≤ x.tmod y ∧ x.tmod y < h) := by
  constructor
  · by_cases one : y = 1
    · simpa [one] using hx
    by_cases negOne : y = -1
    · subst y
      have hx' : x ≠ -h := fun h => safe h rfl
      clear safe
      simp only [Int.tdiv_neg, Int.tdiv_one]
      constructor <;> omega
    clear safe
    by_cases zero : x = 0
    · subst x; simp only [Int.zero_tdiv]; constructor <;> omega
    have absY : 1 < y.natAbs := by
      have posY := Int.natAbs_pos.mpr nz
      have neOne : y.natAbs ≠ 1 := fun h => (Int.natAbs_eq_iff.mp h).elim one negOne
      omega
    have absQ : (x.tdiv y).natAbs < x.natAbs := by
      rw [Int.natAbs_tdiv]; exact Nat.div_lt_self (Int.natAbs_pos.mpr zero) absY
    rcases Int.natAbs_eq x with xsign | xsign <;>
      rcases Int.natAbs_eq (x.tdiv y) with qsign | qsign <;> constructor <;> omega
  · clear safe
    by_cases positive : 0 < y
    · have := Int.lt_tmod_of_pos x positive
      have := Int.tmod_lt_of_pos x positive
      constructor <;> omega
    · have negY : 0 < -y := by omega
      have lo := Int.lt_tmod_of_pos x negY
      have hi := Int.tmod_lt_of_pos x negY
      rw [Int.tmod_neg] at lo hi
      constructor <;> omega

private theorem unsigned_div_bounds (h x y : Int) (hx : 0 ≤ x ∧ x < h)
    (hy : 0 ≤ y ∧ y < h) (nz : y ≠ 0) :
    (0 ≤ x.tdiv y ∧ x.tdiv y < h) ∧ (0 ≤ x.tmod y ∧ x.tmod y < h) :=
  ⟨⟨Int.tdiv_nonneg hx.1 hy.1, Int.lt_of_le_of_lt (Int.tdiv_le_self y hx.1) hx.2⟩,
   ⟨Int.tmod_nonneg y hx.1, Int.lt_trans (Int.tmod_lt_of_pos x (by omega)) hy.2⟩⟩

theorem division_range (op : DivOp) {k x y} (hx : InRange k x) (hy : InRange k y)
    (safe : DivisionSafe k x y) : InRange k (divValue op x y) := by
  obtain ⟨nz, exc⟩ := safe
  cases k <;> first
    | have bounds := signed_div_bounds _ x y (by decide) hx hy nz exc
      cases op <;> first | exact bounds.1 | exact bounds.2
    | have bounds := unsigned_div_bounds _ x y hx hy nz
      cases op <;> first | exact bounds.1 | exact bounds.2

theorem divideValues_safe (op : DivOp) {k x y} (safe : DivisionSafe k x y) :
    divideValues op k x y = some (divValue op x y) := by
  simp [divideValues, invalidDiv_false.mpr safe]

end LeanC.Clight.IntegerModel
