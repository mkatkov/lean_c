import LeanC.Native.CompositeOffset

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Lib.Coqlib (align floor)

namespace Layout

abbrev eight := ZArith.BinInt.Z.of_nat 8

theorem div8 (x : Z) : intOfZ (ZArith.BinInt.Z.div x eight) = intOfZ x / 8 := by
  change intOfZ (zOfInt (intOfZ x / 8)) = _
  rw [intOfZ_zOfInt]

theorem plus (x y : Z) : intOfZ (ZArith.BinInt.Z.add x y) = intOfZ x + intOfZ y :=
  intOfZ_zOfInt _

theorem minus (x y : Z) : intOfZ (ZArith.BinInt.Z.sub x y) = intOfZ x - intOfZ y :=
  intOfZ_zOfInt _

theorem times (x y : Z) : intOfZ (ZArith.BinInt.Z.mul x y) = intOfZ x * intOfZ y :=
  intOfZ_zOfInt _

theorem maximum (x y : Z) : intOfZ (ZArith.BinInt.Z.max x y) = max (intOfZ x) (intOfZ y) := by
  unfold ZArith.BinInt.Z.max
  split
  · exact (Int.max_eq_right ‹_›).symm
  · exact (Int.max_eq_left (by omega)).symm

theorem divides {x y : Z} (h : ZArith.BinInt.Z.divide x y) : intOfZ x ∣ intOfZ y := by
  obtain ⟨k, rfl⟩ := h
  exact ⟨intOfZ k, times _ _⟩

private theorem two_power (n : Nat) : intOfZ (ZArith.Zpower.two_power_nat n) = 2 ^ n := by
  simp only [ZArith.Zpower.two_power_nat, ZArith.BinInt.Z.pow, ZArith.BinInt.Z.of_nat,
    intOfZ_zOfInt]
  split
  · exact False.elim (Int.not_lt_of_ge (Int.natCast_nonneg n) ‹_›)
  · rw [intOfZ_zOfInt]; rfl

/-- Both alignments are powers of two. Numeric order therefore suffices
to guarantee divisibility, including nested composite types. -/
theorem alignment_divides (ce : composite_env) (ty : Ctypes.type) (co : composite)
    (h : intOfZ (alignof ce ty) ≤ intOfZ co.co_alignof) :
    intOfZ (alignof ce ty) ∣ intOfZ co.co_alignof := by
  obtain ⟨i, hi⟩ := alignof_two_p ce ty
  obtain ⟨j, hj⟩ := co.co_alignof_two_p
  rw [hi, hj, two_power, two_power] at h ⊢
  have le : i ≤ j := by
    apply Nat.le_of_not_lt; intro bad
    exact Int.not_lt_of_ge h (Int.pow_lt_pow_of_lt (by decide) bad)
  exact ⟨2 ^ (j - i), by rw [← Int.pow_add, Nat.add_sub_of_le le]⟩

theorem aligned_byte {start : Z} {stride : Int} (h : stride * 8 ∣ intOfZ start) :
    stride ∣ intOfZ (ZArith.BinInt.Z.div start eight) ∧
    intOfZ (ZArith.BinInt.Z.div start eight) * 8 = intOfZ start := by
  rw [div8]
  have back : intOfZ start / 8 * 8 = intOfZ start :=
    Int.ediv_mul_cancel (Int.dvd_trans (Int.dvd_mul_left _ _) h)
  exact ⟨Int.dvd_of_mul_dvd_mul_right (by decide : (8 : Int) ≠ 0) (by rw [back]; exact h), back⟩

theorem aligned_gap {off extent stride : Int} (lt : off < extent) (a : stride ∣ off)
    (b : stride ∣ extent) : off + stride ≤ extent := by
  have := Int.le_of_dvd (by omega : 0 < extent - off) (Int.dvd_sub b a)
  omega

theorem bit_alignment (ce : composite_env) (ty : Ctypes.type) :
    intOfZ (bitalignof ce ty) = intOfZ (alignof ce ty) * 8 := times _ _

theorem bit_size (ce : composite_env) (ty : Ctypes.type) :
    intOfZ (bitsizeof ce ty) = intOfZ (sizeof ce ty) * 8 := times _ _

theorem aligned_end (co : composite) (consistent : composite_consistent ce co) :
    intOfZ (sizeof_composite ce co.co_su co.co_members) ≤ intOfZ co.co_sizeof := by
  rw [consistent.co_consistent_sizeof]
  apply CompCert4Lean.Lib.Coqlib.align_le
  obtain ⟨j, hj⟩ := co.co_alignof_two_p
  change 0 < intOfZ co.co_alignof
  rw [hj, two_power]
  exact Int.pow_pos (by decide)

end Layout
end LeanC.Native.Aggregate
