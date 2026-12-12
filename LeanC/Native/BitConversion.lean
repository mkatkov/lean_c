import LeanC.Native.BitAssign

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Packed

private theorem smaller (x y : Int) (lo : 0 ≤ x) (le : x ≤ y) : shiftScale x ∣ shiftScale y :=
  ⟨shiftScale (y-x), by rw [scale_mul lo (by omega), show x + (y-x) = y by omega]⟩

private theorem window_congr {x y w : Int} (s : Bool) (eq : x % shiftScale w = y % shiftScale w) :
    windowValue s w x = windowValue s w y := by
  let b := windowBase s w
  change (x-b).fmod (shiftScale w) + b = (y-b).fmod (shiftScale w) + b
  have pos := Int.le_of_lt (scale_pos w)
  rw [Int.fmod_eq_emod_of_nonneg _ pos, Int.fmod_eq_emod_of_nonneg _ pos, Int.sub_emod, eq,
    ← Int.sub_emod]

variable {k : IntKind} {w : Nat} {sz : intsize} {sg : signedness}

private theorem cast_window (n : 0 < w ∧ (w : Int) ≤ width k) (limit : width k ≤ 32) (x : Int) :
    windowValue k.signed w (intOfZ (Int.unsigned (word (convertInt (bitResultKind k w) x)))) =
      windowValue k.signed w x := by
  apply window_congr
  have d : shiftScale w ∣ span (bitResultKind k w) := by
    have eq : span (bitResultKind k w) = shiftScale (width k) := by
      rw [bitResultKind]
      split <;> cases k <;> rfl
    rw [eq]
    exact smaller _ _ (by omega) n.2
  have full : shiftScale w ∣ 4294967296 := smaller _ 32 (by omega) (by omega)
  rw [word, Int.unsigned_repr_eq_proof]
  change intOfZ (zOfInt (intOfZ (zOfInt (convertInt (bitResultKind k w) x)) % 4294967296)) %
    shiftScale w = _
  rw [intOfZ_zOfInt, intOfZ_zOfInt, Int.emod_emod_of_dvd _ full, ← Int.emod_emod_of_dvd _ d,
    convert_mod, Int.emod_emod_of_dvd _ d]

/-- An integer expression of any supported width is cast to the actual
lvalue type before assignment. The low bits, interpreted with the declared
field signedness, depend only on the original source value. -/
theorem normalized (ty : intType k = .Tint sz sg noattr)
    (n : 0 < w ∧ (w : Int) ≤ width k) (x : Int) :
    val.Vint (Cop.bitfield_normalize sz sg (zOfInt w) (word (convertInt (bitResultKind k w) x))) =
      intValue (bitResultKind k w) (windowValue k.signed w x) := by
  have limit : width k ≤ 32 := by cases k <;> cases ty <;> decide
  let a := word (convertInt (bitResultKind k w) x)
  let y := intOfZ (Int.unsigned a)
  have repr : word y = a := by unfold y word; rw [zOfInt_intOfZ, Int.repr_unsigned_proof]
  have raw : 0 ≤ y ∧ y < 4294967296 := Int.unsigned_range_proof a
  have signed := signed_window (w := w) (by omega) y
  have unsigned := unsigned_window (w := w) (x := y) (by omega) (by omega)
  rw [repr] at signed unsigned
  rw [slice_word ty, ← cast_window n limit x]
  apply congrArg val.Vint
  cases k <;> cases ty <;> first | exact signed | exact unsigned

end Packed
end LeanC.Native.Aggregate
