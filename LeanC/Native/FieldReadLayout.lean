import LeanC.Native.BitWindow
import LeanC.Native.FieldStorage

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

/-- The parent qualifier participates in the check, even for a plain
member of a volatile container. -/
def readable (s : Selection) : Option FieldRead :=
  if s.1 then none else fieldReadOf s.2.2.spec

def scalarChunk : ScalarKind → memory_chunk
  | .scalarInt .s8 => .Mint8signed
  | .scalarInt .u8 => .Mint8unsigned
  | .scalarInt .s16 => .Mint16signed
  | .scalarInt .u16 => .Mint16unsigned
  | .scalarInt .s32 | .scalarInt .u32 => .Mint32
  | .scalarInt .s64 | .scalarInt .u64 => .Mint64
  | .scalarFloat .binary32 => .Mfloat32
  | .scalarFloat .binary64 => .Mfloat64

def readChunk : FieldRead → memory_chunk
  | .plainRead k => scalarChunk k
  | .sliceRead k _ => match intType k with
    | .Tint sz _ _ => Cop.chunk_for_carrier sz
    | _ => .Mint64

def scalarDatum : ScalarKind → Int → val
  | .scalarInt k, z => intValue k z
  | .scalarFloat f, z => floatValue f (BitVec.ofInt f.width z)

def carrier : FieldRead → Int → val
  | .plainRead k, raw => scalarDatum k raw
  | .sliceRead .., raw => represent raw

def scalarRange : ScalarKind → Int → Prop
  | .scalarInt k, z => InRange k z
  | .scalarFloat f, z => InRange (floatBitsKind f) z

def rawRange : FieldRead → Int → Prop
  | .plainRead k, z => scalarRange k z
  | .sliceRead k _, z => 0 ≤ z ∧ z < span k

def positionOf : bitfield → Int
  | .Full => 0
  | .Bits _ _ pos _ => intOfZ pos

def Describes : FieldRead → bitfield → Prop
  | .plainRead _, bf => bf = .Full
  | .sliceRead k w, .Bits sz sg _ n => intType k = .Tint sz sg noattr ∧ n = zOfInt w
  | _, _ => False

variable {s : Selection} {bf : bitfield} {r : FieldRead} {raw : Int}

private theorem carrier_type {k : IntKind} {sz : intsize} {sg : signedness}
    (size : intOfZ (bitsize_intsize sz) = width k)
    (sign : sg = (if k.signed then .Signed else .Unsigned)) : intType k = .Tint sz sg noattr := by
  subst sg
  cases k <;> cases sz <;> first | rfl | exact False.elim (absurd size (by decide))

theorem read_layout (ok : readable s = some r) (slice : Slice s.2.2.spec bf) :
    annotation s = qualifiedScalar (resultOfRead r) false ∧ Describes r bf := by
  unfold readable at ok
  split at ok
  · contradiction
  rename_i h
  unfold annotation
  rw [Bool.eq_false_iff.mpr h]
  generalize s.2.2.spec = spec at *
  cases spec with
  | compositeField | arrayField => cases ok
  | scalarField m =>
    obtain ⟨k, v⟩ := m
    cases v
    · cases ok; exact ⟨rfl, slice⟩
    · cases ok
  | bitField k w vol pad =>
    cases vol <;> cases pad <;> try cases ok
    rw [fieldReadOf] at ok
    split at ok <;> try contradiction
    cases ok
    cases bf with
    | Full => contradiction
    | Bits sz sg p n =>
      obtain ⟨size, sign, eq⟩ := slice
      exact ⟨rfl, carrier_type size sign, eq⟩

theorem Describes.admits (desc : Describes r bf) (fits : SliceFits bf) (init : rawRange r raw) :
    r.Admits (positionOf bf) raw := by
  cases r with
  | plainRead k =>
    change bf = .Full at desc
    subst bf
    cases k <;> exact ⟨rfl, init⟩
  | sliceRead k w =>
    cases bf with
    | Full => contradiction
    | Bits sz sg pos n =>
      obtain ⟨ty, rfl⟩ := desc
      obtain ⟨start, positive, stop⟩ := fits
      have size : intOfZ (bitsize_intsize sz) = width k ∧ width k ≤ 32 := by
        cases k <;> cases ty <;> exact ⟨rfl, by decide⟩
      rw [intOfZ_zOfInt, size.1] at stop
      rw [intOfZ_zOfInt] at positive
      exact ⟨size.2, by omega, start, stop, init⟩

theorem scalar_access (ce : composite_env) (k : ScalarKind) :
    access_mode (qualifiedScalar k false) = .By_value (scalarChunk k) ∧
    sizeof ce (qualifiedScalar k false) = size_chunk (scalarChunk k) ∧
    alignof ce (qualifiedScalar k false) = size_chunk (scalarChunk k) ∧
    type_is_volatile (qualifiedScalar k false) = false := by
  cases k with
  | scalarInt k => cases k <;> exact ⟨rfl,rfl,rfl,rfl⟩
  | scalarFloat f => cases f <;> exact ⟨rfl,rfl,rfl,rfl⟩

theorem read_access (ok : readable s = some r) (slice : Slice s.2.2.spec bf) (ce : composite_env) :
    sizeof ce (annotation s) = size_chunk (readChunk r) ∧
    alignof ce (annotation s) = size_chunk (readChunk r) ∧ type_is_volatile (annotation s) = false := by
  obtain ⟨ty, h⟩ := read_layout ok slice
  rw [ty]
  cases r with
  | plainRead k => exact (scalar_access ce k).2
  | sliceRead k w =>
    cases bf with
    | Full => contradiction
    | Bits sz sg pos n =>
      obtain ⟨carrierTy, _⟩ := h
      rw [resultOfRead, bitResultKind]
      split <;> cases k <;> cases carrierTy <;> exact ⟨rfl,rfl,rfl⟩


theorem LiveField.access {ge : genv} {e : env} {m : mem} {b : block} {first : Selection}
    {a : expr} {off : Int} (live : LiveField ge e m b first s a off bf) (ok : readable s = some r)
    (p : CompCert4Lean.Common.Memtype.permission) : Mem.valid_access m (readChunk r) b (zOfInt off) p := by
  obtain ⟨size, align, _⟩ := read_access ok live.slice ge.genv_cenv
  constructor
  · intro byte h
    apply live.permission
    change intOfZ (zOfInt off) ≤ intOfZ byte ∧ intOfZ byte <
      intOfZ (ZArith.BinInt.Z.add (zOfInt off) (size_chunk (readChunk r))) at h
    rw [Layout.plus, intOfZ_zOfInt, ← size] at h
    exact h
  · have aligned := live.range.aligned
    rw [align] at aligned
    have chunk := Layout.divides (CompCert4Lean.Common.Memdata.align_size_chunk_divides (readChunk r))
    obtain ⟨n, eq⟩ := Int.dvd_trans chunk aligned
    refine ⟨zOfInt n, ?_⟩
    change zOfInt off = zOfInt (intOfZ (align_chunk (readChunk r)) * intOfZ (zOfInt n))
    rw [intOfZ_zOfInt, eq]

end LeanC.Native.Aggregate
