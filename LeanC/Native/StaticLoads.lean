import LeanC.Native.StaticLayout

namespace LeanC.Native.Static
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
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.AST (init_data init_data_size init_data_list_size globvar memory_chunk prog_defmap)
open CompCert4Lean.Common.Memdata (decode_val memval)
open CompCert4Lean.Lib

private theorem convert_low (k : IntKind) (x : Int) :
    convertInt k (x % span k) = convertInt k x := by
  change (x % span k - lowerBound k).fmod (span k) + lowerBound k =
    (x - lowerBound k).fmod (span k) + lowerBound k
  have pos : 0 ≤ span k := by cases k <;> decide
  rw [Int.fmod_eq_emod_of_nonneg _ pos, Int.fmod_eq_emod_of_nonneg _ pos,
    Int.sub_emod, Int.emod_emod, ← Int.sub_emod]

private theorem sign_low8 (x : Z) :
    Int.sign_ext (zOfInt 8) (Int.zero_ext (zOfInt 8) (Integers.Int.repr x)) =
    Int.sign_ext (zOfInt 8) (Integers.Int.repr x) := by
  have eq : Integers.Int.repr x = word (intOfZ x) := by rw [word, zOfInt_intOfZ]
  rw [eq, narrow_word, sign8, sign8]
  exact congrArg word (convert_low .s8 _)

private theorem sign_low16 (x : Z) :
    Int.sign_ext (zOfInt 16) (Int.zero_ext (zOfInt 16) (Integers.Int.repr x)) =
    Int.sign_ext (zOfInt 16) (Integers.Int.repr x) := by
  have eq : Integers.Int.repr x = word (intOfZ x) := by rw [word, zOfInt_intOfZ]
  rw [eq, zero16, sign16, sign16]
  exact congrArg word (convert_low .s16 _)

private theorem decode_signed8 (bytes : List memval) :
    decode_val .Mint8signed bytes = Val.sign_ext (zOfInt 8) (decode_val .Mint8unsigned bytes) := by
  simp only [decode_val]
  split
  · exact congrArg val.Vint (sign_low8 _).symm
  · rfl

private theorem decode_signed16 (bytes : List memval) :
    decode_val .Mint16signed bytes = Val.sign_ext (zOfInt 16) (decode_val .Mint16unsigned bytes) := by
  simp only [decode_val]
  split
  · exact congrArg val.Vint (sign_low16 _).symm
  · rfl

variable {m : mem} {b : block} {pos : Z} {k : IntKind} {z : Int}

private theorem signed_load {s u : memory_chunk} {n : Z} {v : val}
    (size : size_chunk s = size_chunk u) (aligned : align_chunk s = align_chunk u)
    (decode : ∀ bytes, decode_val s bytes = Val.sign_ext n (decode_val u bytes))
    (load : Mem.load u m b pos = some v) :
    Mem.load s m b pos = some (Val.sign_ext n v) := by
  obtain ⟨bytes, read, eq⟩ := Mem.load_loadbytes _ _ _ _ _ load
  have valid := (Mem.load_valid_access _ _ _ _ _ load).2
  rw [eq, ← decode]
  exact Mem.loadbytes_load _ _ _ _ _ (by rw [size]; exact read) (by rw [aligned]; exact valid)

variable {F V : Type} {ge : Genv.t F V}

/-- CompCert describes narrow integer initialization by an unsigned load.
For signed declarations, read the same bytes using the declared chunk. -/
theorem initialized_head {tail : List init_data} (range : InRange k z)
    (ready : Genv.load_store_init_data ge m b pos (integerInit k z :: tail)) :
    Mem.load (chunk k) m b pos = some (intValue k z) ∧
      Genv.load_store_init_data ge m b (ZArith.BinInt.Z.add pos (zOfInt (integerBytes k))) tail := by
  cases k <;> obtain ⟨h,rest⟩ := ready <;> refine ⟨?_,rest⟩
  case s32 | u32 | s64 | u64 => exact h
  case s8 =>
    have read := signed_load (s := .Mint8signed) (u := .Mint8unsigned) rfl rfl decode_signed8 h
    change Mem.load .Mint8signed m b pos =
      some (.Vint (Int.sign_ext (zOfInt 8) (Int.zero_ext (zOfInt 8) (Integers.Int.repr (zOfInt z))))) at read
    rw [sign_low8] at read
    change Mem.load .Mint8signed m b pos = some (.Vint (Int.sign_ext (zOfInt 8) (word z))) at read
    rw [sign8, convert_preserves range] at read
    exact read
  case s16 =>
    have read := signed_load (s := .Mint16signed) (u := .Mint16unsigned) rfl rfl decode_signed16 h
    change Mem.load .Mint16signed m b pos =
      some (.Vint (Int.sign_ext (zOfInt 16) (Int.zero_ext (zOfInt 16) (Integers.Int.repr (zOfInt z))))) at read
    rw [sign_low16] at read
    change Mem.load .Mint16signed m b pos = some (.Vint (Int.sign_ext (zOfInt 16) (word z))) at read
    rw [sign16, convert_preserves range] at read
    exact read
  case u8 =>
    change Mem.load .Mint8unsigned m b pos = some (.Vint (Int.zero_ext (zOfInt 8) (word z))) at h
    change 0 ≤ z ∧ z < 256 at range
    rw [narrow_word, Int.emod_eq_of_lt range.1 range.2] at h
    exact h
  case u16 =>
    change Mem.load .Mint16unsigned m b pos = some (.Vint (Int.zero_ext (zOfInt 16) (word z))) at h
    change 0 ≤ z ∧ z < 65536 at range
    rw [zero16, Int.emod_eq_of_lt range.1 range.2] at h
    exact h


theorem initialized_element {zs : List Int} {i : Nat} (range : ∀ x ∈ zs, InRange k x)
    (ready : Genv.load_store_init_data ge m b pos (zs.map (integerInit k))) (atIndex : zs[i]? = some z) :
    Mem.load (chunk k) m b (zOfInt (intOfZ pos + integerBytes k * i)) = some (intValue k z) := by
  induction zs generalizing i pos with
  | nil => simp at atIndex
  | cons hd tl ih =>
    obtain ⟨read, rest⟩ := initialized_head (range hd (.head _)) ready
    cases i with
    | zero =>
      cases atIndex
      rw [Int.natCast_zero, Int.mul_zero, Int.add_zero, zOfInt_intOfZ]
      exact read
    | succ i =>
      have h := ih (fun x mem => range x (.tail _ mem)) rest (i := i) atIndex
      rw [Aggregate.Layout.plus, intOfZ_zOfInt] at h
      rw [Int.natCast_add, Int.natCast_one, Int.mul_add, Int.mul_one, Int.add_comm (_ * _), ← Int.add_assoc]
      exact h

end LeanC.Native.Static
