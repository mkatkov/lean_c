import LeanC.Native.BitConversion
import LeanC.Native.Integer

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
open CompCert4Lean.Common.Events (E0)

namespace Packed

variable {ge : genv} {e : env} {le : temp_env} {m after : mem} {b : block} {o : ptrofs}
    {s : Selection} {a rhs : expr} {bf : bitfield} {k src : IntKind} {w : Nat} {raw x : Int}
    {sz : intsize} {sg : signedness} {p : Z}

/-- The store and its source interpretation share the exact carrier,
slice, offset and post-memory. -/
def Written (a : expr) (b : block) (o : ptrofs) (bf : bitfield) (k : IntKind)
    (w : Nat) (x : Int) (m after : mem) : Prop :=
  InRange (bitResultKind k w) (windowValue k.signed w x) ∧
    ∃ sz sg p, bf = .Bits sz sg p (zOfInt w) ∧ intType k = .Tint sz sg noattr ∧
      Cop.store_bitfield (typeof a) sz sg p (zOfInt w) m (.Vptr b o)
        (intValue (bitResultKind k w) (convertInt (bitResultKind k w) x)) after
        (intValue (bitResultKind k w) (windowValue k.signed w x))

theorem Written.read (h : Written a b o bf k w x m after)
    (loc : ExactLocation ge e le after a b o bf) :
    ExactValue ge e le after a (intValue (bitResultKind k w) (windowValue k.signed w x)) := by
  obtain ⟨_, _, _, _, rfl, _, write⟩ := h
  exact read_exact loc (.deref_loc_bitfield _ _ _ _ _ (read_back write))

theorem Written.store (h : Written a b o bf k w x m after) :
    ∃ v, Mem.store (readChunk (.sliceRead k w)) m b (Ptrofs.unsigned o) v = some after := by
  obtain ⟨_, _, _, _, rfl, ty, write⟩ := h
  rw [readChunk, ty]
  generalize intValue _ (convertInt _ _) = u at write
  generalize intValue _ (windowValue _ _ _) = v at write
  generalize typeof a = t at write
  cases write with
  | store_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ store => exact ⟨_, store⟩

theorem Written.neighbor {q n : Z} {otherSign : signedness} {other : expr} {v : val}
    (h : Written a b o (.Bits sz sg p (zOfInt w)) k w x m after)
    (loc : ∀ mem', ExactLocation ge e le mem' other b o (.Bits sz otherSign q n))
    (prior : eval_expr ge e le m other v)
    (apart : intOfZ p + w ≤ intOfZ q ∨ intOfZ q + intOfZ n ≤ intOfZ p) :
    ExactValue ge e le after other v := by
  obtain ⟨_, _, _, _, eq, _, write⟩ := h
  cases eq
  have read := read_required (loc m) prior
  cases read with
  | deref_loc_bitfield _ _ _ _ _ old =>
    exact read_exact (loc after) (.deref_loc_bitfield _ _ _ _ _
      (adjacent write old (by rw [intOfZ_zOfInt]; exact apart)))

/-- Derive both the old load and the right-hand conversion. Only the
initialized bytes, write permission and a checked integer value are needed. -/
theorem update_at (slice : Slice s.2.2.spec bf) (fits : SliceFits bf)
    (loc : ExactLocation ge e le m a b o bf)
    (ty : typeof a = annotation s) (ok : readable s = some (.sliceRead k w))
    (init : rawRange (.sliceRead k w) raw)
    (load : Mem.loadv (readChunk (.sliceRead k w)) m (.Vptr b o) =
      some (carrier (.sliceRead k w) raw))
    (writable : Mem.valid_access m (readChunk (.sliceRead k w)) b (Ptrofs.unsigned o) .Writable)
    (rhsTy : typeof rhs = intType src) (range : InRange src x)
    (arg : ExactValue ge e le m rhs (intValue src x)) :
    ∃ after, Written a b o bf k w x m after ∧ ∀ xi fn c tr next,
      step1 xi ge (.State fn (.Sassign a rhs) c e le m) tr next ↔
        tr = E0 ∧ next = .State fn .Sskip c e le after := by
  obtain ⟨anno, desc⟩ := read_layout ok slice
  have domain := desc.admits fits init
  obtain ⟨z, source⟩ := (readFieldValue_domain _ _ _).mpr domain
  have prior := (field_deref desc fits init source load).2
  rw [← anno, ← ty] at prior
  have dest : typeof a = intType (bitResultKind k w) := by
    rw [ty, anno, resultOfRead]
    cases bitResultKind k w <;> rfl
  have cast := int_cast src (bitResultKind k w) range m
  rw [← rhsTy, ← dest] at cast
  cases bf with
  | Full => contradiction
  | Bits sz sg p n =>
    obtain ⟨carrierTy, rfl⟩ := desc
    obtain ⟨_, positive, start, stop, _⟩ := domain
    have size : 0 < w ∧ (w : Int) ≤ width k := by omega
    rw [readChunk, carrierTy] at writable
    cases prior with
    | deref_loc_bitfield _ _ _ _ _ old =>
      obtain ⟨after, write⟩ := store_exists old writable (word (convertInt (bitResultKind k w) x))
      rw [normalized carrierTy size, ← slice_word carrierTy] at write
      exact ⟨after, ⟨slice_range k w x size, sz, sg, p, rfl, carrierTy, write⟩,
        exact_step loc arg cast write⟩

end Packed
end LeanC.Native.Aggregate
