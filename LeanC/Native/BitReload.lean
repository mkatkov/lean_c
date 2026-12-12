import LeanC.Native.BitExtract
import LeanC.Native.FieldEvaluation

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

variable {sz : intsize} {sg : signedness} {p w : Z} {m after : mem} {b : block} {o : ptrofs}
    {ty : Ctypes.type} {v x : val}

private theorem reload {y : Int.int}
    (stored : Mem.storev (Cop.chunk_for_carrier sz) m (.Vptr b o) (.Vint y) = some after) :
    ∃ z, Mem.loadv (Cop.chunk_for_carrier sz) after (.Vptr b o) = some (.Vint z) ∧
      ∀ j : Z, 0 ≤ intOfZ j → intOfZ j < intOfZ (Cop.bitsize_carrier sz) →
        Int.testbit z j = Int.testbit y j := by
  rw [Mem.storev] at stored
  rw [Mem.loadv, Mem.load_store_same _ _ _ _ _ _ stored]
  cases sz
  case I32 => exact ⟨_,rfl,fun _ _ _ => rfl⟩
  case I8 | IBool =>
    refine ⟨Int.zero_ext (zOfInt 8) y, rfl, ?_⟩
    intro j lo hi
    rw [zero_bit _ _ lo]
    exact ite_eq_left hi
  case I16 =>
    refine ⟨Int.zero_ext (zOfInt 16) y, rfl, ?_⟩
    intro j lo hi
    rw [zero_bit _ _ lo]
    exact ite_eq_left hi

private theorem reload_extract {y : Int.int} {q n : Z}
    (stored : Mem.storev (Cop.chunk_for_carrier sz) m (.Vptr b o) (.Vint y) = some after)
    (pos : 0 ≤ intOfZ q) (width : 0 < intOfZ n)
    (fits : intOfZ q + intOfZ n ≤ intOfZ (Cop.bitsize_carrier sz)) (sg : signedness) :
    ∃ z, Mem.loadv (Cop.chunk_for_carrier sz) after (.Vptr b o) = some (.Vint z) ∧
      Cop.bitfield_extract sz sg q n z = Cop.bitfield_extract sz sg q n y := by
  obtain ⟨z, read, same⟩ := reload stored
  refine ⟨z, read, extract_local _ _ pos width (Int.le_trans fits (carrier_limit _)) ?_⟩
  intro i h
  unfold Occupies at h
  exact same i (by omega) (by omega)

/-- A successful Clight store writes the normalized value observable on a
subsequent read. Reloading may discard bits above the carrier width. -/
theorem read_back (write : Cop.store_bitfield ty sz sg p w m (.Vptr b o) x after v) :
    Cop.load_bitfield ty sz sg p w after (.Vptr b o) v := by
  cases write with
  | store_bitfield_intro _ _ _ _ _ _ _ _ old new _ pos width fits sign _ stored =>
    change intOfZ (ZArith.BinInt.Z.add p w) ≤ intOfZ (Cop.bitsize_carrier sz) at fits
    rw [Layout.plus] at fits
    obtain ⟨z, read, eq⟩ := reload_extract stored (q := p) (n := w) pos width.1 fits sg
    have result : Cop.bitfield_extract sz sg p w z = Cop.bitfield_normalize sz sg w new :=
      eq.trans (extract_insert _ _ old new pos width.1 (Int.le_trans fits (carrier_limit _)))
    rw [← result]
    exact .load_bitfield_intro _ _ _ _ _ _ _ _ _ pos width (by
      change intOfZ (ZArith.BinInt.Z.add p w) ≤ _
      rw [Layout.plus]; exact fits) sign read

/-- Preservation for any other loaded slice of the same carrier. It can
have different signedness and can lie on either side of the updated bits. -/
theorem adjacent {otherTy : Ctypes.type} {otherSign : signedness} {q n : Z} {observed : val}
    (write : Cop.store_bitfield ty sz sg p w m (.Vptr b o) x after v)
    (prior : Cop.load_bitfield otherTy sz otherSign q n m (.Vptr b o) observed)
    (apart : intOfZ p + intOfZ w ≤ intOfZ q ∨ intOfZ q + intOfZ n ≤ intOfZ p) :
    Cop.load_bitfield otherTy sz otherSign q n after (.Vptr b o) observed := by
  cases write with
  | store_bitfield_intro _ _ _ _ _ _ _ _ old new _ pos width fits _ loaded stored =>
    cases prior with
    | load_bitfield_intro _ _ _ _ _ _ _ _ _ start positive limit sign other =>
      cases Option.some.inj (other.symm.trans loaded)
      have sum : intOfZ q + intOfZ n ≤ intOfZ (Cop.bitsize_carrier sz) := by
        rw [← Layout.plus]; exact limit
      change intOfZ (ZArith.BinInt.Z.add p w) ≤ intOfZ (Cop.bitsize_carrier sz) at fits
      rw [Layout.plus] at fits
      obtain ⟨z, read, eq⟩ := reload_extract stored (q := q) (n := n) start positive.1 sum otherSign
      have bound := carrier_limit sz
      have result : Cop.bitfield_extract sz otherSign q n z =
          Cop.bitfield_extract sz otherSign q n old :=
        eq.trans (extract_other sz otherSign old new pos width.1 (Int.le_trans fits bound)
          start positive.1 (Int.le_trans sum bound) apart)
      rw [← result]
      exact .load_bitfield_intro _ _ _ _ _ _ _ _ _ start positive limit sign read

end Packed
end LeanC.Native.Aggregate
