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
open LeanC.Clight.FloatModel
open CompCert4Lean.Common.AST (memory_chunk)
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)

variable {ge : genv} {e : env} {le : temp_env} {m after : mem} {b : block}
    {first s : Selection} {a : expr} {off : Int} {bf : bitfield} {r : FieldRead} {raw : Int}

/-- It is the whole loaded carrier that must be disjoint from the write.
Two members of a union or two packed slices need not satisfy this. -/
theorem LiveField.read_after_store (live : LiveField ge e m b first s a off bf)
    (ty : typeof a = annotation s) (ok : readable s = some r) (init : rawRange r raw)
    (load : Mem.load (readChunk r) m b (zOfInt off) = some (carrier r raw))
    {chunk : memory_chunk} {dest : block} {delta : Z} {v : val}
    (stored : Mem.store chunk m dest delta v = some after)
    (disjoint : b ≠ dest ∨ off + intOfZ (sizeof ge.genv_cenv (annotation s)) ≤ intOfZ delta ∨
      intOfZ delta + intOfZ (size_chunk chunk) ≤ off) :
    ∃ z, readFieldValue r (positionOf bf) raw = some z ∧ scalarRange (resultOfRead r) z ∧
      ∀ le, ExactValue ge e le after a (scalarDatum (resultOfRead r) z) := by
  apply read_at live.slice live.fits live.unsigned (fun le => live.location le after) ty ok init
  refine (Mem.load_store_other _ _ _ _ _ _ stored _ _ _ ?_).trans load
  change b ≠ dest ∨
    intOfZ (ZArith.BinInt.Z.add (zOfInt off) (size_chunk (readChunk r))) ≤ intOfZ delta ∨
    intOfZ (ZArith.BinInt.Z.add delta (size_chunk chunk)) ≤ intOfZ (zOfInt off)
  rw [Layout.plus, Layout.plus, intOfZ_zOfInt, ← (read_access ok live.slice ge.genv_cenv).1]
  exact disjoint

private theorem deref_requires_load {ofs : ptrofs} {v : val}
    (desc : Describes r bf)
    (read : deref_loc (qualifiedScalar (resultOfRead r) false) after b ofs bf v) :
    ∃ x, Mem.loadv (readChunk r) after (.Vptr b ofs) = some x := by
  cases r with
  | plainRead k =>
    change bf = .Full at desc
    subst bf
    have mode := (scalar_access (PTree.empty _) k).1
    cases read with
    | deref_loc_value _ _ h load =>
      cases mode.symm.trans h
      exact ⟨_,load⟩
    | deref_loc_copy h | deref_loc_reference h => cases mode.symm.trans h
  | sliceRead k w =>
    cases bf with
    | Full => contradiction
    | Bits sz sg pos n =>
      obtain ⟨ty, rfl⟩ := desc
      rw [readChunk, ty]
      generalize qualifiedScalar (resultOfRead (.sliceRead k w)) false = t at read
      cases read with
      | deref_loc_bitfield _ _ _ _ _ h =>
        cases h with
        | load_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ _ _ load => exact ⟨_,load⟩

/-- Even a single missing byte rules out every Clight value, including
Vundef. This applies regardless of what was stored while the field was live. -/
theorem LiveField.unreadable (live : LiveField ge e m b first s a off bf)
    (ty : typeof a = annotation s) (ok : readable s = some r)
    {byte : Z} (inside : InField ge.genv_cenv (annotation s) off byte)
    (lost : ¬ Mem.perm after b byte .Cur .Readable) (le : temp_env) (v : val) :
    ¬eval_expr ge e le after a v := by
  obtain ⟨anno, desc⟩ := read_layout ok live.slice
  have loc := live.location le after
  have denied : ∀ v, ¬deref_loc (typeof a) after b (Ptrofs.repr (zOfInt off)) bf v := by
    intro x read
    rw [ty, anno] at read
    obtain ⟨_, h⟩ := deref_requires_load desc read
    rw [Mem.loadv, live.unsigned] at h
    apply lost
    apply (Mem.load_valid_access _ _ _ _ _ h).1
    change intOfZ (zOfInt off) ≤ intOfZ byte ∧ intOfZ byte <
      intOfZ (ZArith.BinInt.Z.add (zOfInt off) (size_chunk (readChunk r)))
    rw [Layout.plus, intOfZ_zOfInt, ← (read_access ok live.slice ge.genv_cenv).1]
    exact inside
  exact fun run => denied v (read_required loc run)

theorem LiveField.after_free (live : LiveField ge e m b first s a off bf)
    (ty : typeof a = annotation s) (ok : readable s = some r)
    {lo hi byte : Z} (freed : Mem.free m b lo hi = some after)
    (overlap : intOfZ lo ≤ intOfZ byte ∧ intOfZ byte < intOfZ hi)
    (inside : InField ge.genv_cenv (annotation s) off byte) (le : temp_env) (v : val) :
    ¬eval_expr ge e le after a v :=
  live.unreadable ty ok inside (Mem.perm_free_2 _ _ _ _ _ freed byte _ _ overlap) le v

theorem LiveField.after_release (live : LiveField ge e m b first s a off bf)
    (ty : typeof a = annotation s) (ok : readable s = some r) {before : mem}
    (released : Mem.free_list before (blocks_of_env ge e) = some after) (le : temp_env) (v : val) :
    ¬eval_expr ge e le after a v := by
  have firstByte : InField ge.genv_cenv (annotation s) off (zOfInt off) := by
    unfold InField
    rw [intOfZ_zOfInt, (read_access ok live.slice ge.genv_cenv).1]
    have pos : 0 < intOfZ (size_chunk (readChunk r)) :=
      CompCert4Lean.Common.Memdata.size_chunk_pos _
    omega
  exact live.unreadable ty ok firstByte (live.revoked released _ _ _ firstByte) le v

end LeanC.Native.Aggregate
