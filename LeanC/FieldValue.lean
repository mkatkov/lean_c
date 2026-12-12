import LeanC.Clight.FieldReads
import LeanC.HeapSource

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel

def rawRange : FieldRead → Int → Prop
  | .plainRead k, z => scalarRange k z
  | .sliceRead k _, z => 0 ≤ z ∧ z < span k

theorem scale_mul {m n : Int} (hm : 0 ≤ m) (hn : 0 ≤ n) :
    shiftScale m * shiftScale n = shiftScale (m + n) := by
  change ((↑((2 : Nat) ^ m.toNat)) : Int) * (↑((2 : Nat) ^ n.toNat)) = ↑((2 : Nat) ^ (m+n).toNat)
  rw [← Int.natCast_mul, ← Nat.pow_add, show m.toNat + n.toNat = (m+n).toNat by omega]

theorem window_bounds (s : Bool) (w x : Int) :
    windowBase s w ≤ windowValue s w x ∧
    windowValue s w x < windowBase s w + shiftScale w ∧
    windowValue s w x % shiftScale w = x % shiftScale w := by
  have pos := scale_pos w
  let b := windowBase s w
  have eq : windowValue s w x = (x - b) % shiftScale w + b := by
    change (x - b).fmod (shiftScale w) + b = _
    rw [Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt pos)]
  rw [eq, Int.emod_add_emod, Int.sub_add_cancel]
  have := Int.emod_nonneg (x-b) (Int.ne_of_gt pos)
  have := Int.emod_lt_of_pos (x-b) pos
  unfold b at *
  omega

private theorem scale_mono {a b : Int} (le : a ≤ b) : shiftScale a ≤ shiftScale b := by
  change ((↑((2 : Nat) ^ a.toNat)) : Int) ≤ ↑((2 : Nat) ^ b.toNat)
  rw [Int.natCast_pow, Int.natCast_pow]
  rcases Nat.eq_or_lt_of_le (show a.toNat ≤ b.toNat by omega) with eq | lt
  · rw [eq]; exact Int.le_refl _
  · exact Int.le_of_lt (Int.pow_lt_pow_of_lt (by decide) lt)

/-- Narrow unsigned slices have a signed result type, but their extracted
value must be zero-extended. The unused high bit makes this safe. -/
theorem slice_range (k : IntKind) (n : Nat) (x : Int) (wide : 0 < n ∧ (n : Int) ≤ width k) :
    InRange (bitResultKind k n) (windowValue k.signed n x) := by
  let y := windowValue k.signed n x
  have twice : shiftScale n = shiftScale (n-1 : Int) * 2 := by
    have h := scale_mul (m := (n : Int)-1) (n := 1) (by omega) (by decide)
    rw [Int.sub_add_cancel] at h
    exact h.symm
  have res : bitResultKind k n = (if (n : Int) < width k then signedBitKind k else k) := by
    unfold bitResultKind
    change (if decide ((n : Int) < width k) = true then _ else _) = _
    simp
  change InRange (bitResultKind k n) y
  rw [res]
  have half := scale_mono (show (n : Int)-1 ≤ width k - 1 by omega)
  have full := scale_mono wide.2
  obtain ⟨lo, hi, _⟩ := window_bounds k.signed n x
  have lim : InRange (signedBitKind k) y ↔
      -shiftScale (width k - 1) ≤ y ∧ y < shiftScale (width k - 1) := by
    cases k <;> exact Iff.rfl
  change windowBase k.signed n ≤ y at lo
  change y < windowBase k.signed n + shiftScale n at hi
  cases sign : k.signed with
  | true =>
    rw [sign] at lo hi
    change -shiftScale ((n : Int)-1) ≤ y at lo
    change y < -shiftScale ((n : Int)-1) + shiftScale n at hi
    have signed : signedBitKind k = k := by cases k <;> first | rfl | contradiction
    rw [signed] at lim ⊢
    rw [ite_id]
    exact lim.mpr (by omega)
  | false =>
    rw [sign] at lo hi
    change 0 ≤ y at lo
    change y < 0 + shiftScale n at hi
    split
    · rename_i small
      have := scale_mono (show (n : Int) ≤ width k - 1 by omega)
      exact lim.mpr (by omega)
    · have zero : lowerBound k = 0 := by cases k <;> first | rfl | contradiction
      have spanEq : span k = shiftScale (width k) := by cases k <;> rfl
      unfold InRange
      rw [zero, spanEq]
      exact ⟨lo, by omega⟩

/-- The source operation checks the entire carrier and the interpreted
result, including full-width unsigned and narrow signed results. -/
theorem field_ranges {r : FieldRead} {pos raw z : Int}
    (read : readFieldValue r pos raw = some z) :
    rawRange r raw ∧ scalarRange (resultOfRead r) z := by
  have ok := (readFieldValue_domain _ _ _).mp ⟨_,read⟩
  cases r with
  | plainRead k =>
    cases k <;> rw [readFieldValue] at read <;> split at read <;> try contradiction
    all_goals
      obtain ⟨rfl,range⟩ := checkInt_some.mp read
      exact ⟨range,range⟩
  | sliceRead k w =>
    obtain ⟨_,positive,start,stop,lo,hi⟩ := ok
    rw [readFieldValue] at read
    split at read <;> try contradiction
    cases Option.some.inj read
    have sign : decide (lowerBound k < 0) = k.signed := by cases k <;> decide
    refine ⟨⟨lo,hi⟩,?_⟩
    change InRange (bitResultKind k w) (windowValue (decide (lowerBound k < 0)) w _)
    rw [sign]
    exact slice_range _ _ _ (by omega)

end LeanC.Native.Aggregate
