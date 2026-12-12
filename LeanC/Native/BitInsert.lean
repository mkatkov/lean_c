import LeanC.Native.LayoutArithmetic

namespace LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Lib
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

namespace Packed

variable {i p w : Z}

def Position (i : Z) : Prop := 0 ≤ intOfZ i ∧ intOfZ i < 32

/-- Membership in the half-open interval of bits occupied by a field. -/
def Occupies (p w i : Z) : Prop := intOfZ p ≤ intOfZ i ∧ intOfZ i < intOfZ p + intOfZ w

instance (p w i : Z) : Decidable (Occupies p w i) := by unfold Occupies; infer_instance

private def select {P Q : Prop} {A : Type}
    (d : CompCert4Lean.Foundation.Logic.Support.Sumbool P Q) (a b : A) : A :=
  match d with
  | .left _ => a
  | .right _ => b

private theorem branch (x y : Z) {A : Type} (a b : A) :
    select (Coqlib.zlt x y) a b = if intOfZ x < intOfZ y then a else b := by
  unfold select
  split
  · rename_i h _
    exact (ite_eq_left h).symm
  · rename_i h _
    change intOfZ y ≤ intOfZ x at h
    exact (ite_eq_right (by omega)).symm

theorem zero_bit (w : Z) (x : Int.int) (nonneg : 0 ≤ intOfZ i) :
    Int.testbit (Int.zero_ext w x) i = if intOfZ i < intOfZ w then Int.testbit x i else false := by
  rw [Int.bits_zero_ext_proof _ _ _ nonneg]
  exact branch _ _ _ _

theorem sign_bit (w : Z) (x : Int.int) (valid : Position i) :
    Int.testbit (Int.sign_ext w x) i =
      Int.testbit x (if intOfZ i < intOfZ w then i else ZArith.BinInt.Z.sub w (zOfInt 1)) := by
  rw [Int.bits_sign_ext_proof _ _ _ valid]
  exact congrArg (Int.testbit x) (branch _ _ _ _)

theorem count (valid : Position p) : Int.unsigned (Integers.Int.repr p) = p := by
  apply Int.unsigned_repr_proof_api
  change 0 ≤ intOfZ p ∧ intOfZ p ≤ 4294967295
  unfold Position at valid
  omega

theorem shl_bit (x : Int.int) (pos : Position p) (valid : Position i) :
    Int.testbit (Int.shl x (Integers.Int.repr p)) i =
      if intOfZ i < intOfZ p then false else Int.testbit x (ZArith.BinInt.Z.sub i p) := by
  rw [Int.bits_shl_proof _ _ _ valid, count pos]
  exact branch _ _ _ _

theorem shru_bit (x : Int.int) (pos : Position p) (valid : Position i) (limit : intOfZ i + intOfZ p < 32) :
    Int.testbit (Int.shru x (Integers.Int.repr p)) i = Int.testbit x (ZArith.BinInt.Z.add i p) := by
  rw [Int.bits_shru_proof _ _ _ valid, count pos]
  have h : intOfZ (ZArith.BinInt.Z.add i p) < intOfZ Int.zwordsize := by
    rw [Layout.plus]; exact limit
  exact (branch _ _ _ _).trans (ite_eq_left h)

private def mask (w : Z) :=
  Integers.Int.repr (ZArith.BinInt.Z.sub (ZArith.Zpower.two_p w) (zOfInt 1))

private theorem mask_bit (width : 0 ≤ intOfZ w) (valid : Position i) :
    Int.testbit (mask w) i = decide (intOfZ i < intOfZ w) := by
  have eq : Int.zero_ext w Int.mone = Int.and Int.mone (mask w) := Int.zero_ext_and_proof w _ width
  have bit := congrArg (fun v => Int.testbit v i) eq
  rw [zero_bit _ _ valid.1, Int.bits_and_proof _ _ _ valid, Int.bits_mone_proof _ valid,
    Bool.true_and] at bit
  rw [← bit]
  simp


/-- Clight's shift, mask and merge change exactly the selected bits.
This includes a field ending at bit 32 and a full-width field. -/
theorem inserted_bit (old x : Int.int) (pos : Position p) (width : 0 ≤ intOfZ w)
    (valid : Position i) :
    Int.testbit (Int.bitfield_insert p w old x) i =
      if Occupies p w i then Int.testbit x (ZArith.BinInt.Z.sub i p) else Int.testbit old i := by
  change Int.testbit (Integers.Int.or (Int.shl (Int.zero_ext w x) (Integers.Int.repr p))
    (Int.and old (Integers.Int.not (Int.shl (mask w) (Integers.Int.repr p))))) i = _
  rw [Int.bits_or_proof _ _ _ valid, Int.bits_and_proof _ _ _ valid,
    Int.bits_not_proof _ _ valid, shl_bit _ pos valid, shl_bit _ pos valid]
  unfold Occupies
  by_cases before : intOfZ i < intOfZ p
  · simp [before, Int.not_le_of_gt before]
  · have j : Position (ZArith.BinInt.Z.sub i p) := by
      unfold Position at *
      rw [Layout.minus]; omega
    rw [ite_eq_right before, ite_eq_right before, zero_bit _ _ j.1, mask_bit width j, Layout.minus]
    by_cases inside : intOfZ i - intOfZ p < intOfZ w
    · simp [inside, show intOfZ p ≤ intOfZ i by omega, show intOfZ i < intOfZ p + intOfZ w by omega]
    · simp [inside, show ¬intOfZ i < intOfZ p + intOfZ w by omega]

end Packed
end LeanC.Native.Aggregate
