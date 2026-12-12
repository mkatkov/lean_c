import LeanC.Native.VolatileValue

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

variable {se : Senv.t} {k : ScalarKind} {id : ident} {b : block} {ofs : ptrofs}
    {m after : mem} {tr : trace} {out : val} {x : Int}

/-- The source observation includes the complete input payload. Several
payloads can give the same narrow result, with distinguishable traces. -/
def input (k : ScalarKind) (id : ident) (ofs : ptrofs) (x : Int) :=
  event.Event_vload (scalarChunk k) id ofs (payload k x)

def output (k : ScalarKind) (id : ident) (ofs : ptrofs) (x : Int) :=
  event.Event_vstore (scalarChunk k) id ofs (payload k x)

def Read (k : ScalarKind) (id : ident) (ofs : ptrofs) (tr : trace) (v : val) :=
  ∃ x, InRange (register k) x ∧ tr = [input k id ofs x] ∧ v = scalarDatum k (result k x)

theorem Read.observe (h : Read k id ofs tr out) :
    ∃ x, InRange (register k) x ∧ tr = [input k id ofs x] ∧ scalarRange k (result k x) ∧
      readBack k out = some (result k x) := by
  obtain ⟨z,range,rfl,rfl⟩ := h
  exact ⟨z,range,rfl,in_range range,read_back (in_range range)⟩

/-- Characterize every input permitted by CompCert's external relation,
including pointer-valued replies when public symbols exist. -/
theorem load_iff (sym : se.find_symbol id = some b) (vol : se.block_is_volatile b = true)
    (xi : ExternalCalls) :
    external_call xi (.EF_vload (scalarChunk k)) se [.Vptr b ofs] m tr out after ↔
      after = m ∧ (Read k id ofs tr out ∨
        ∃ ev, pointerReply se k ev out ∧ tr = [.Event_vload (scalarChunk k) id ofs ev]) := by
  change volatile_load_sem _ _ _ _ _ _ _ ↔ _
  constructor
  · intro h
    cases h with
    | volatile_load_sem_intro _ _ _ _ _ run =>
      cases run with
      | volatile_load_nonvol _ bad _ => cases vol.symm.trans bad
      | volatile_load_vol name ev v _ found matched =>
        cases se.find_symbol_injective id name sym found
        refine ⟨rfl, ?_⟩
        rcases signal_iff.mp matched with ⟨z,range,rfl,rfl⟩ | ⟨chunk,j,blk,o,pub,addr,rfl,rfl⟩
        · exact .inl ⟨z,range,rfl,normalized k z⟩
        · refine .inr ⟨_,⟨chunk,j,blk,o,pub,addr,rfl,?_⟩,rfl⟩
          rw [chunk]; rfl
  · rintro ⟨rfl,⟨z,_,rfl,rfl⟩|⟨ev,⟨chunk,j,blk,o,pub,addr,rfl,rfl⟩,rfl⟩⟩
    · rw [← normalized]
      exact .volatile_load_sem_intro _ _ _ _ _ (.volatile_load_vol _ _ _ _ _ _ _ vol sym (signal _ _ _))
    · rw [chunk]
      exact .volatile_load_sem_intro _ _ _ _ _ (.volatile_load_vol _ _ _ _ _ _ (.Vptr blk o) vol sym
        (.ev_match_ptr _ _ _ pub addr))

theorem load_numeric (sym : se.find_symbol id = some b) (vol : se.block_is_volatile b = true)
    (ok : Numeric se k) (xi : ExternalCalls) :
    external_call xi (.EF_vload (scalarChunk k)) se [.Vptr b ofs] m tr out after ↔
      after = m ∧ Read k id ofs tr out := by
  rw [load_iff sym vol]
  constructor
  · rintro ⟨same,reply|⟨_,⟨chunk,j,_,_,pub,_⟩,_⟩⟩
    · exact ⟨same,reply⟩
    · rw [ok chunk j] at pub; contradiction
  · exact fun h => ⟨h.1,.inl h.2⟩

theorem numeric_required (sym : se.find_symbol id = some b) (vol : se.block_is_volatile b = true)
    (xi : ExternalCalls) (m : mem) (ofs : ptrofs) :
    Numeric se k ↔ ∀ tr out after,
      external_call xi (.EF_vload (scalarChunk k)) se [.Vptr b ofs] m tr out after →
      Read k id ofs tr out := by
  constructor
  · intro ok tr out after h; exact ((load_numeric sym vol ok xi).mp h).2
  · intro all chunk j
    cases pub : se.public_symbol j with
    | false => rfl
    | true =>
      obtain ⟨blk, found⟩ := se.public_symbol_exists j pub
      obtain ⟨_,_,_,bad⟩ := all _ _ m ((load_iff sym vol xi).mpr
        ⟨rfl,.inr ⟨_,⟨chunk,j,blk,Ptrofs.zero,pub,found,rfl,rfl⟩,rfl⟩⟩)
      cases k with
      | scalarInt i => cases i <;> cases bad
      | scalarFloat f => cases f <;> cases bad

/-- The destination conversion has already taken place. Unlike input,
output has a unique scalar payload even if the program exports symbols. -/
theorem store_iff (sym : se.find_symbol id = some b) (vol : se.block_is_volatile b = true)
    (range : scalarRange k x) (xi : ExternalCalls) :
    external_call xi (.EF_vstore (scalarChunk k)) se [.Vptr b ofs,scalarDatum k x] m tr out after ↔
      tr = [output k id ofs x] ∧ out = .Vundef ∧ after = m := by
  have stable : Val.load_result (scalarChunk k) (scalarDatum k x) = scalarDatum k x :=
    carrier_roundtrip (r := .plainRead k) (bf := .Full) rfl range
  change volatile_store_sem _ _ _ _ _ _ _ ↔ _
  constructor
  · intro h
    cases h with
    | volatile_store_sem_intro _ _ _ _ _ _ run =>
      cases run with
      | volatile_store_nonvol _ _ bad _ => cases vol.symm.trans bad
      | volatile_store_vol name ev _ _ found matched =>
        cases se.find_symbol_injective id name sym found
        rw [stable] at matched
        cases eventval_match_determ_2 _ _ _ _ _ matched (signal se k x)
        exact ⟨rfl,rfl,rfl⟩
  · rintro ⟨rfl,rfl,rfl⟩
    refine .volatile_store_sem_intro _ _ _ _ _ _ (.volatile_store_vol _ _ _ _ _ _ _ vol sym ?_)
    rw [stable]
    exact signal _ _ _

end LeanC.Native.Volatile
