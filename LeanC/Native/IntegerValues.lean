import LeanC.Clight.Integer
import LeanC.Native.Arithmetic

namespace LeanC.Native
open LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def intType : IntKind → Ctypes.type
  | .s8 => .Tint .I8 .Signed Ctypes.noattr
  | .u8 => scalarType .unsignedByte
  | .s16 => .Tint .I16 .Signed Ctypes.noattr
  | .u16 => .Tint .I16 .Unsigned Ctypes.noattr
  | .s32 => scalarType .signedInt
  | .u32 => .Tint .I32 .Unsigned Ctypes.noattr
  | .s64 => .Tlong .Signed Ctypes.noattr
  | .u64 => .Tlong .Unsigned Ctypes.noattr

def longWord (x : Int) := Integers.Int64.repr (zOfInt x)

def intValue (k : IntKind) (x : Int) : val :=
  match k with
  | .s64 | .u64 => .Vlong (longWord x)
  | _ => represent x

theorem promotion_type (k : IntKind) : Ctypes.typeconv (intType k) = intType (promoteInt k) := by
  cases k <;> rfl

theorem common_type (a b : IntKind) :
    Cop.binarith_type (Cop.classify_binarith (intType a) (intType b)) = intType (commonInt a b) := by
  cases a <;> cases b <;> rfl

theorem unsigned_word {x : Int} (h : 0 ≤ x ∧ x ≤ 4294967295) :
    Integers.Int.unsigned (word x) = zOfInt x := by
  apply Integers.Int.unsigned_repr_proof_api
  change 0 ≤ intOfZ (zOfInt x) ∧ intOfZ (zOfInt x) ≤ 4294967295
  rw [intOfZ_zOfInt]
  exact h

theorem signed_long {x : Int} (h : InRange .s64 x) :
    Integers.Int64.signed (longWord x) = zOfInt x := by
  apply Integers.Int64.signed_repr_proof
  change -9223372036854775808 ≤ intOfZ (zOfInt x) ∧ intOfZ (zOfInt x) ≤ 9223372036854775807
  rw [intOfZ_zOfInt]
  change -9223372036854775808 ≤ x ∧ x < 9223372036854775808 at h
  omega

theorem unsigned_long {x : Int} (h : InRange .u64 x) :
    Integers.Int64.unsigned (longWord x) = zOfInt x := by
  apply Integers.Int64.unsigned_repr_proof
  change 0 ≤ intOfZ (zOfInt x) ∧ intOfZ (zOfInt x) ≤ 18446744073709551615
  rw [intOfZ_zOfInt]
  change 0 ≤ x ∧ x < 18446744073709551616 at h
  omega

def observeInt : IntKind → val → Option Int
  | .s8, .Vint i | .s16, .Vint i | .s32, .Vint i => some (intOfZ (Integers.Int.signed i))
  | .u8, .Vint i | .u16, .Vint i | .u32, .Vint i => some (intOfZ (Integers.Int.unsigned i))
  | .s64, .Vlong i => some (intOfZ (Integers.Int64.signed i))
  | .u64, .Vlong i => some (intOfZ (Integers.Int64.unsigned i))
  | _, _ => none

theorem observe_int {k : IntKind} {x : Int} (h : InRange k x) :
    observeInt k (intValue k x) = some x := by
  cases k with
  | s64 => simp only [observeInt, intValue, signed_long h, intOfZ_zOfInt]
  | u64 => simp only [observeInt, intValue, unsigned_long h, intOfZ_zOfInt]
  | s8 | s16 | s32 =>
    simp only [InRange, lowerBound, span] at h
    simp only [observeInt, intValue, represent, signed_word (x := x) (by unfold Fits; omega), intOfZ_zOfInt]
  | u8 | u16 | u32 =>
    simp only [InRange, lowerBound, span] at h
    simp only [observeInt, intValue, represent, unsigned_word (x := x) (by omega), intOfZ_zOfInt]

theorem convert_mod (k : IntKind) (x : Int) : convertInt k x % span k = x % span k := by
  change ((x - lowerBound k).fmod (span k) + lowerBound k) % span k = _
  rw [Int.fmod_eq_emod_of_nonneg _ (by cases k <;> decide), Int.emod_add_emod, Int.sub_add_cancel]

theorem word_congr {x y : Int} (h : x % 4294967296 = y % 4294967296) : word x = word y := by
  rw [← Integers.Int.repr_unsigned_proof (word x), ← Integers.Int.repr_unsigned_proof (word y)]
  unfold word
  rw [Integers.Int.unsigned_repr_eq_proof, Integers.Int.unsigned_repr_eq_proof]
  change word (intOfZ (zOfInt x) % 4294967296) = word (intOfZ (zOfInt y) % 4294967296)
  rw [intOfZ_zOfInt, intOfZ_zOfInt, h]

theorem long_congr {x y : Int} (h : x % 18446744073709551616 = y % 18446744073709551616) :
    longWord x = longWord y := by
  rw [← Integers.Int64.repr_unsigned_proof (longWord x), ← Integers.Int64.repr_unsigned_proof (longWord y)]
  unfold longWord
  rw [Integers.Int64.unsigned_repr_eq_proof, Integers.Int64.unsigned_repr_eq_proof]
  change longWord (intOfZ (zOfInt x) % 18446744073709551616) =
    longWord (intOfZ (zOfInt y) % 18446744073709551616)
  rw [intOfZ_zOfInt, intOfZ_zOfInt, h]

private theorem low_long (x : Int) : Integers.Int.repr (Integers.Int64.unsigned (longWord x)) = word x := by
  unfold longWord
  rw [Integers.Int64.unsigned_repr_eq_proof]
  change word (intOfZ (zOfInt x) % 18446744073709551616) = _
  rw [intOfZ_zOfInt]
  exact word_congr (Int.emod_emod_of_dvd _ (by decide))

private theorem shifted_product (k : IntKind) (x scale : Int) (pos : 0 < scale)
    (size : scale * span k = 4294967296) :
    word (x * scale) = word (convertInt k x * scale) := by
  apply word_congr
  rw [← size, Int.mul_comm x, Int.mul_comm (convertInt k x), Int.mul_emod_mul_of_pos _ _ pos,
    Int.mul_emod_mul_of_pos _ _ pos, convert_mod]

/-- Sign extension is a left shift followed by an arithmetic right shift.
After shifting, the converted signed representative is in the I32 range. -/
theorem sign8 (x : Int) : Integers.Int.sign_ext (zOfInt 8) (word x) = word (convertInt .s8 x) := by
  have r := convert_range .s8 x
  change -128 ≤ convertInt .s8 x ∧ convertInt .s8 x < 128 at r
  have fit : Fits (convertInt .s8 x * 16777216) := by unfold Fits; omega
  rw [Integers.Int.sign_ext_shr_shl_proof _ _ (by change (0 : Int) < 8 ∧ (8 : Int) ≤ 32; decide)]
  rw [Integers.Int.shl_mul_proof]
  change Integers.Int.shr (Integers.Int.mul (word x) (word 16777216)) (word 24) = _
  rw [word_mul, shifted_product .s8 x 16777216 (by decide) rfl, Integers.Int.shr_div_two_p_proof,
    signed_word fit]
  change word (intOfZ (zOfInt (convertInt .s8 x * 16777216)) / 16777216) = _
  rw [intOfZ_zOfInt, Int.mul_ediv_cancel _ (by decide)]

theorem sign16 (x : Int) : Integers.Int.sign_ext (zOfInt 16) (word x) = word (convertInt .s16 x) := by
  have r := convert_range .s16 x
  change -32768 ≤ convertInt .s16 x ∧ convertInt .s16 x < 32768 at r
  have fit : Fits (convertInt .s16 x * 65536) := by unfold Fits; omega
  rw [Integers.Int.sign_ext_shr_shl_proof _ _ (by change (0 : Int) < 16 ∧ (16 : Int) ≤ 32; decide)]
  rw [Integers.Int.shl_mul_proof]
  change Integers.Int.shr (Integers.Int.mul (word x) (word 65536)) (word 16) = _
  rw [word_mul, shifted_product .s16 x 65536 (by decide) rfl, Integers.Int.shr_div_two_p_proof,
    signed_word fit]
  change word (intOfZ (zOfInt (convertInt .s16 x * 65536)) / 65536) = _
  rw [intOfZ_zOfInt, Int.mul_ediv_cancel _ (by decide)]

theorem zero16 (x : Int) : Integers.Int.zero_ext (zOfInt 16) (word x) = word (x % 65536) := by
  rw [← Integers.Int.repr_unsigned_proof (Integers.Int.zero_ext _ _),
    Integers.Int.zero_ext_mod_proof_api _ _ (by change (0 : Int) ≤ 16 ∧ (16 : Int) < 32; decide)]
  unfold word
  rw [Integers.Int.unsigned_repr_eq_proof]
  change word (intOfZ (zOfInt (intOfZ (zOfInt x) % 4294967296)) % 65536) = _
  rw [intOfZ_zOfInt, intOfZ_zOfInt, Int.emod_emod_of_dvd _ (by decide : (65536 : Int) ∣ 4294967296)]
  rfl

/-- Separate the destination's subword conversion from the two possible
source registers. Clight's cast classifier chooses these same operations. -/
private def resize (dst : IntKind) (i : Integers.Int.int) (l : Integers.Int64.int) : val :=
  match dst with
  | .s8 => .Vint (Integers.Int.sign_ext (zOfInt 8) i)
  | .u8 => .Vint (Integers.Int.zero_ext (zOfInt 8) i)
  | .s16 => .Vint (Integers.Int.sign_ext (zOfInt 16) i)
  | .u16 => .Vint (Integers.Int.zero_ext (zOfInt 16) i)
  | .s32 | .u32 => .Vint i
  | .s64 | .u64 => .Vlong l

private theorem resized (k : IntKind) (x : Int) :
    resize k (word x) (longWord x) = intValue k (convertInt k x) := by
  cases k with
  | s8 => exact congrArg val.Vint (sign8 x)
  | s16 => exact congrArg val.Vint (sign16 x)
  | u8 =>
    change val.Vint _ = val.Vint (word ((x - 0).fmod 256 + 0))
    rw [narrow_word, Int.sub_zero, Int.add_zero, Int.fmod_eq_emod_of_nonneg _ (by decide)]
  | u16 =>
    change val.Vint _ = val.Vint (word ((x - 0).fmod 65536 + 0))
    rw [zero16, Int.sub_zero, Int.add_zero, Int.fmod_eq_emod_of_nonneg _ (by decide)]
  | s32 => exact congrArg val.Vint (word_congr (convert_mod .s32 x).symm)
  | u32 => exact congrArg val.Vint (word_congr (convert_mod .u32 x).symm)
  | s64 => exact congrArg val.Vlong (long_congr (convert_mod .s64 x).symm)
  | u64 => exact congrArg val.Vlong (long_congr (convert_mod .u64 x).symm)

/-- All 64 combinations of integer source and destination type, including
signed extension, low-word truncation, and changes of signedness. -/
theorem int_cast (src dst : IntKind) {x : Int} (range : InRange src x) (m : mem) :
    Cop.sem_cast (intValue src x) (intType src) (intType dst) m =
      some (intValue dst (convertInt dst x)) := by
  rw [← resized]
  cases src with
  | s8 | s16 | s32 =>
    simp only [InRange, lowerBound, span] at range
    have h : longWord x = Integers.Int64.repr (Integers.Int.signed (word x)) :=
      congrArg Integers.Int64.repr (signed_word (by unfold Fits; omega)).symm
    rw [h]
    cases dst <;> rfl
  | u8 | u16 | u32 =>
    simp only [InRange, lowerBound, span] at range
    have h : longWord x = Integers.Int64.repr (Integers.Int.unsigned (word x)) :=
      congrArg Integers.Int64.repr (unsigned_word (by omega)).symm
    rw [h]
    cases dst <;> rfl
  | s64 | u64 =>
    rw [← low_long]
    cases dst <;> rfl

theorem common_values (a b : IntKind) {x y : Int} (hx : InRange a x) (hy : InRange b y) (m : mem) :
    let ty := Cop.binarith_type (Cop.classify_binarith (intType a) (intType b))
    let k := commonInt a b
    ty = intType k ∧
    Cop.sem_cast (intValue a x) (intType a) ty m = some (intValue k (convertInt k x)) ∧
    Cop.sem_cast (intValue b y) (intType b) ty m = some (intValue k (convertInt k y)) := by
  dsimp only
  rw [common_type]
  exact ⟨rfl, int_cast _ _ hx m, int_cast _ _ hy m⟩

end LeanC.Native
