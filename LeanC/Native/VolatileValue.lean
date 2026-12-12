import LeanC.Native.ExternalCall

namespace LeanC.Native.Volatile
open LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (ident memory_chunk type_of_chunk external_function)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A narrow volatile read receives a full 32-bit event payload before
the declared sign or zero extension. Floating inputs are raw IEEE bits. -/
def register : ScalarKind → IntKind
  | .scalarInt .s64 | .scalarInt .u64 | .scalarFloat .binary64 => .u64
  | _ => .u32

def result : ScalarKind → Int → Int
  | .scalarInt i, x => convertInt i x
  | .scalarFloat _, x => x

def payload : ScalarKind → Int → eventval
  | .scalarInt .s64, x | .scalarInt .u64, x => .EVlong (longWord x)
  | .scalarInt _, x => .EVint (word x)
  | .scalarFloat .binary32, x => .EVsingle ⟨BitVec.ofInt 32 x⟩
  | .scalarFloat .binary64, x => .EVfloat ⟨BitVec.ofInt 64 x⟩

variable {k : ScalarKind} {x : Int} {se : Senv.t} {ev : eventval} {v : val}

theorem in_range (fits : InRange (register k) x) : scalarRange k (result k x) := by
  cases k with
  | scalarInt i => exact convert_range i x
  | scalarFloat f => cases f <;> exact fits

theorem normalized (k : ScalarKind) (x : Int) :
    Val.load_result (scalarChunk k) (scalarDatum k x) = scalarDatum k (result k x) := by
  cases k with
  | scalarFloat f => cases f <;> rfl
  | scalarInt i => have eq := resized i x; cases i <;> exact eq

theorem signal (se : Senv.t) (k : ScalarKind) (x : Int) :
    eventval_match se (payload k x) (type_of_chunk (scalarChunk k)) (scalarDatum k x) := by
  cases k with
  | scalarFloat f => cases f <;> constructor
  | scalarInt i => cases i <;> constructor

private theorem word_of_bits (i : int) :
    ∃ z, InRange .u32 z ∧ i = word z := by
  refine ⟨intOfZ (Int.unsigned i), Int.unsigned_range_proof i, ?_⟩
  rw [word, zOfInt_intOfZ, Int.repr_unsigned_proof]

private theorem long_of_bits (i : int64) :
    ∃ z, InRange .u64 z ∧ i = longWord z := by
  refine ⟨intOfZ (Int64.unsigned i), Int64.unsigned_range_proof i, ?_⟩
  rw [longWord, zOfInt_intOfZ, Int64.repr_unsigned_proof]

/-- The pointer alternative is real on x86-64. A volatile Mint64 event
may supply the address of any public symbol. -/
def pointerReply (se : Senv.t) (k : ScalarKind) (ev : eventval) (v : val) :=
  scalarChunk k = .Mint64 ∧ ∃ id b ofs, se.public_symbol id = true ∧
    se.find_symbol id = some b ∧ ev = .EVptr_global id ofs ∧ v = .Vptr b ofs

theorem signal_iff :
    eventval_match se ev (type_of_chunk (scalarChunk k)) v ↔
    (∃ x, InRange (register k) x ∧ ev = payload k x ∧ v = scalarDatum k x) ∨
    pointerReply se k ev v := by
  constructor
  · intro h
    generalize eq : type_of_chunk (scalarChunk k) = ty at h
    cases h with
    | ev_match_int i =>
      obtain ⟨z, fits, rfl⟩ := word_of_bits i
      left; refine ⟨z, ?_⟩
      cases k with
      | scalarInt i => cases i <;> first | exact ⟨fits,rfl,rfl⟩ | cases eq
      | scalarFloat f => cases f <;> cases eq
    | ev_match_long i =>
      obtain ⟨z, fits, rfl⟩ := long_of_bits i
      left; refine ⟨z, ?_⟩
      cases k with
      | scalarInt i => cases i <;> first | exact ⟨fits,rfl,rfl⟩ | cases eq
      | scalarFloat f => cases f <;> cases eq
    | ev_match_single f =>
      cases k with
      | scalarInt i => cases i <;> cases eq
      | scalarFloat fmt =>
        cases fmt <;> try cases eq
        left
        refine ⟨f.bits.toNat, ⟨Int.natCast_nonneg _, Int.ofNat_lt.mpr f.bits.isLt⟩, ?_, ?_⟩ <;>
          simp [payload, scalarDatum, floatValue, BinaryFloatFormat.width]
    | ev_match_float f =>
      cases k with
      | scalarInt i => cases i <;> cases eq
      | scalarFloat fmt =>
        cases fmt <;> try cases eq
        left
        refine ⟨f.bits.toNat, ⟨Int.natCast_nonneg _, Int.ofNat_lt.mpr f.bits.isLt⟩, ?_, ?_⟩ <;>
          simp [payload, scalarDatum, floatValue, BinaryFloatFormat.width]
    | ev_match_ptr id b ofs pub sym =>
      right; refine ⟨?_,id,b,ofs,pub,sym,rfl,rfl⟩
      cases k with
      | scalarInt i => cases i <;> first | rfl | cases eq
      | scalarFloat f => cases f <;> cases eq
  · rintro (⟨z,_,rfl,rfl⟩|⟨chunk,id,b,ofs,pub,sym,rfl,rfl⟩)
    · exact signal _ _ _
    · rw [chunk]; exact .ev_match_ptr _ _ _ pub sym

def Numeric (se : Senv.t) (k : ScalarKind) :=
  scalarChunk k = .Mint64 → ∀ id, se.public_symbol id = false

theorem numeric_iff :
    Numeric se k ↔ ∀ ev v, eventval_match se ev (type_of_chunk (scalarChunk k)) v →
      ∃ x, InRange (register k) x ∧ ev = payload k x ∧ v = scalarDatum k x := by
  constructor
  · intro valid ev v h
    rcases signal_iff.mp h with yes | ⟨chunk,id,_,_,pub,_⟩
    · exact yes
    · rw [valid chunk id] at pub; contradiction
  · intro all chunk id
    cases pub : se.public_symbol id with
    | false => rfl
    | true =>
      obtain ⟨b,sym⟩ := se.public_symbol_exists id pub
      obtain ⟨x,_,bad,_⟩ := all _ _ (signal_iff.mpr (.inr ⟨chunk,id,b,Ptrofs.zero,pub,sym,rfl,rfl⟩))
      cases k with
      | scalarInt i => cases i <;> cases bad
      | scalarFloat f => cases f <;> cases bad

end LeanC.Native.Volatile
