import LeanC.Native.FieldReadLayout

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
open LeanC.Clight.FloatModel
open CompCert4Lean.Common.AST (memory_chunk)
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)

variable {r : FieldRead} {raw : Int}

private theorem scalar_roundtrip {k : ScalarKind} (h : scalarRange k raw) :
    Val.load_result (scalarChunk k) (scalarDatum k raw) = scalarDatum k raw := by
  cases k with
  | scalarFloat f => cases f <;> rfl
  | scalarInt k =>
    change InRange k raw at h
    cases k <;> try rfl
    case s8 =>
      change val.Vint (Int.sign_ext (zOfInt 8) (word raw)) = val.Vint (word raw)
      rw [sign8, convert_preserves h]
    case s16 =>
      change val.Vint (Int.sign_ext (zOfInt 16) (word raw)) = val.Vint (word raw)
      rw [sign16, convert_preserves h]
    case u8 =>
      change val.Vint (Int.zero_ext (zOfInt 8) (word raw)) = val.Vint (word raw)
      change 0 ≤ raw ∧ raw < 256 at h
      rw [narrow_word, Int.emod_eq_of_lt h.1 h.2]
    case u16 =>
      change val.Vint (Int.zero_ext (zOfInt 16) (word raw)) = val.Vint (word raw)
      change 0 ≤ raw ∧ raw < 65536 at h
      rw [zero16, Int.emod_eq_of_lt h.1 h.2]

theorem carrier_roundtrip {bf : bitfield} (desc : Describes r bf) (init : rawRange r raw) :
    Val.load_result (readChunk r) (carrier r raw) = carrier r raw := by
  cases r with
  | plainRead k => exact scalar_roundtrip init
  | sliceRead k w =>
    cases bf with
    | Full => contradiction
    | Bits sz sg pos n =>
      obtain ⟨ty,_⟩ := desc
      cases k <;> cases ty
      case s8.refl | u8.refl => exact scalar_roundtrip (k := .scalarInt .u8) (raw := raw) init
      case s16.refl | u16.refl => exact scalar_roundtrip (k := .scalarInt .u16) (raw := raw) init
      all_goals rfl

variable {ge : genv} {e : env} {m m' : mem} {b : block} {first s : Selection}
    {a : expr} {off : Int} {bf : bitfield}

theorem LiveField.after_store (live : LiveField ge e m b first s a off bf)
    {chunk : memory_chunk} {dest : block} {delta : Z} {v : val}
    (stored : Mem.store chunk m dest delta v = some m') : LiveField ge e m' b first s a off bf :=
  { live with
    valid := Mem.store_valid_block_1 _ _ _ _ _ _ stored b live.valid
    permission := fun byte k p h => Mem.perm_store_1 _ _ _ _ _ _ stored b byte k p (live.permission byte k p h) }

/-- A carrier is initialized by an actual CompCert memory store. For a
bit-field this writes the full unit, including its neighbors. -/
theorem LiveField.initialize (live : LiveField ge e m b first s a off bf)
    (ok : readable s = some r) (init : rawRange r raw) :
    ∃ after, Mem.store (readChunk r) m b (zOfInt off) (carrier r raw) = some after ∧
      LiveField ge e after b first s a off bf ∧
      Mem.load (readChunk r) after b (zOfInt off) = some (carrier r raw) := by
  obtain ⟨after, stored⟩ := Mem.valid_access_store _ _ _ _ (carrier r raw) (live.access ok .Writable)
  refine ⟨after, stored, live.after_store stored, ?_⟩
  rw [Mem.load_store_same _ _ _ _ _ _ stored, carrier_roundtrip (read_layout ok live.slice).2 init]

end LeanC.Native.Aggregate
