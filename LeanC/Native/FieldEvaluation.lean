import LeanC.Native.FieldInitialization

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

variable {ge : genv} {e : env} {le : temp_env} {m : mem} {b : block} {ofs : ptrofs}
    {a : expr} {v : val} {bf : bitfield} {r : FieldRead} {raw z : Int}

private theorem deref_unique {ty : Ctypes.type} {x y : val}
    (left : deref_loc ty m b ofs bf x) (right : deref_loc ty m b ofs bf y) : x = y := by
  cases left with
  | deref_loc_value chunk v mode loaded =>
    cases right with
    | deref_loc_value _ _ mode' loaded' =>
      cases mode.symm.trans mode'
      exact Option.some.inj (loaded.symm.trans loaded')
    | deref_loc_reference h | deref_loc_copy h => cases mode.symm.trans h
  | deref_loc_reference mode | deref_loc_copy mode =>
    cases right with
    | deref_loc_value _ _ h _ => cases mode.symm.trans h
    | _ => rfl
  | deref_loc_bitfield _ _ _ _ _ read =>
    cases right with
    | deref_loc_bitfield _ _ _ _ _ read' =>
      cases read with
      | load_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ _ _ load =>
        cases read' with
        | load_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ _ _ load' =>
          cases Option.some.inj (load.symm.trans load')
          rfl

theorem read_required {ofs : ptrofs} {v : val} (loc : ExactLocation ge e le m a b ofs bf)
    (run : eval_expr ge e le m a v) : deref_loc (typeof a) m b ofs bf v := by
  have place := (loc _ _ _).mpr ⟨rfl,rfl,rfl⟩
  cases place <;> cases run with
  | eval_Elvalue _ _ _ _ _ other read =>
    obtain ⟨rfl,rfl,rfl⟩ := (loc _ _ _).mp other
    exact read

theorem read_exact (loc : ExactLocation ge e le m a b ofs bf)
    (read : deref_loc (typeof a) m b ofs bf v) : ExactValue ge e le m a v := by
  have place := (loc _ _ _).mpr ⟨rfl,rfl,rfl⟩
  intro x
  constructor
  · exact fun h => deref_unique (read_required loc h) read
  · rintro rfl
    exact .eval_Elvalue _ _ _ _ _ place read

variable {k : IntKind} {w : Nat} {sz : intsize} {sg : signedness} {pos : Z}

private def narrower (x y : Z) : Bool :=
  match CompCert4Lean.Lib.Coqlib.zlt x y with
  | .left _ => true
  | .right _ => false

private def readSign (sz : intsize) (sg : signedness) (w : Nat) : signedness :=
  if narrower (zOfInt w) (bitsize_intsize sz) then .Signed else sg

private theorem slice_annotation (ty : intType k = .Tint sz sg noattr) :
    qualifiedScalar (.scalarInt (bitResultKind k w)) false = .Tint sz (readSign sz sg w) noattr := by
  have size : intOfZ (bitsize_intsize sz) = width k := by cases k <;> cases ty <;> rfl
  have res : bitResultKind k w = (if (w : Int) < width k then signedBitKind k else k) := by
    unfold bitResultKind
    change (if decide ((w : Int) < width k) = true then _ else _) = _
    simp
  rw [res, readSign, narrower]
  split
  · rename_i lt
    split
    · cases k <;> cases ty <;> rfl
    · rename_i no _
      change intOfZ (bitsize_intsize sz) ≤ intOfZ (zOfInt w) at no
      rw [size, intOfZ_zOfInt] at no
      omega
  · rename_i ge
    split
    · rename_i no _
      change intOfZ (zOfInt w) < intOfZ (bitsize_intsize sz) at no
      rw [size, intOfZ_zOfInt] at no
      omega
    · cases k <;> cases ty <;> rfl

theorem slice_word (ty : intType k = .Tint sz sg noattr) (w : Nat) (x : Int) :
    intValue (bitResultKind k w) x = .Vint (word x) := by
  rw [bitResultKind]
  split <;> cases k <;> cases ty <;> rfl

private theorem slice_extract (ty : intType k = .Tint sz sg noattr)
    (ar : (FieldRead.sliceRead k w).Admits (intOfZ pos) raw)
    (source : readFieldValue (.sliceRead k w) (intOfZ pos) raw = some z) :
    scalarRange (.scalarInt (bitResultKind k w)) z ∧
    val.Vint (Cop.bitfield_extract sz sg pos (zOfInt w) (word raw)) =
      intValue (bitResultKind k w) z := by
  obtain ⟨size, positive, start, stop, lo, hi⟩ := ar
  have spanBound : span k ≤ 4294967296 := by cases k <;> cases ty <;> decide
  have sign : decide (lowerBound k < 0) = k.signed := by cases k <;> decide
  rw [readFieldValue] at source
  split at source <;> try contradiction
  cases Option.some.inj source
  change scalarRange _ (windowValue (decide (lowerBound k < 0)) w (raw.fdiv (shiftScale (intOfZ pos)))) ∧
    _ = intValue _ (windowValue (decide (lowerBound k < 0)) w (raw.fdiv (shiftScale (intOfZ pos))))
  rw [sign]
  refine ⟨slice_range k w _ (by omega), ?_⟩
  have eq := extract_window k.signed (x := raw) (p := intOfZ pos) (w := w)
    (by omega) (by omega) (by omega)
  rw [zOfInt_intOfZ] at eq
  rw [slice_word ty, ← eq]
  cases k <;> cases ty <;> rfl


theorem field_deref (desc : Describes r bf) (fits : SliceFits bf) (init : rawRange r raw)
    (source : readFieldValue r (positionOf bf) raw = some z)
    (load : Mem.loadv (readChunk r) m (.Vptr b ofs) = some (carrier r raw)) :
    scalarRange (resultOfRead r) z ∧
    deref_loc (qualifiedScalar (resultOfRead r) false) m b ofs bf (scalarDatum (resultOfRead r) z) := by
  have domain := desc.admits fits init
  cases r with
  | plainRead k =>
    change bf = .Full at desc
    subst bf
    have eq : raw = z := by
      cases k with
      | scalarInt i => exact ((checkInt_some (k := i) (z := raw) (v := z)).mp source).1
      | scalarFloat f => exact ((checkInt_some (k := floatBitsKind f) (z := raw) (v := z)).mp source).1
    subst z
    exact ⟨init, .deref_loc_value _ _ (scalar_access (PTree.empty _) k).1 load⟩
  | sliceRead k w =>
    cases bf with
    | Full => contradiction
    | Bits sz sg pos n =>
      obtain ⟨ty, rfl⟩ := desc
      obtain ⟨range, extracted⟩ := slice_extract ty domain source
      have same : Cop.bitsize_carrier sz = bitsize_intsize sz := by cases k <;> cases ty <;> rfl
      have chunk : readChunk (.sliceRead k w) = Cop.chunk_for_carrier sz := by
        rw [readChunk, ty]
      rw [chunk] at load
      obtain ⟨start, positive, stop⟩ := fits
      refine ⟨range, ?_⟩
      change deref_loc (qualifiedScalar (.scalarInt (bitResultKind k w)) false) m b ofs _
        (intValue (bitResultKind k w) z)
      rw [← extracted, slice_annotation ty]
      refine .deref_loc_bitfield _ _ _ _ _ (.load_bitfield_intro _ _ _ _ _ _ _ _ _
        start ⟨positive, ?_⟩ ?_ rfl load)
      · change intOfZ (zOfInt w) ≤ intOfZ (bitsize_intsize sz)
        omega
      · change intOfZ (ZArith.BinInt.Z.add pos (zOfInt w)) ≤ intOfZ (Cop.bitsize_carrier sz)
        rw [Layout.plus, same]
        exact stop

variable {s : Selection} {off : Int}

/-- Source definedness and exact Clight evaluation for each initialized
read. No successful evaluation of the Clight expression is assumed. -/
theorem read_at (slice : Slice s.2.2.spec bf) (fits : SliceFits bf)
    (unsigned : Ptrofs.unsigned (Ptrofs.repr (zOfInt off)) = zOfInt off)
    (loc : ∀ le, ExactLocation ge e le m a b (Ptrofs.repr (zOfInt off)) bf)
    (ty : typeof a = annotation s) (ok : readable s = some r)
    (init : rawRange r raw) (load : Mem.load (readChunk r) m b (zOfInt off) = some (carrier r raw)) :
    ∃ z, readFieldValue r (positionOf bf) raw = some z ∧ scalarRange (resultOfRead r) z ∧
      ∀ le, ExactValue ge e le m a (scalarDatum (resultOfRead r) z) := by
  obtain ⟨anno, desc⟩ := read_layout ok slice
  obtain ⟨z, source⟩ := (readFieldValue_domain _ _ _).mpr (desc.admits fits init)
  have hv : Mem.loadv (readChunk r) m (.Vptr b (Ptrofs.repr (zOfInt off))) = some (carrier r raw) := by
    rw [Mem.loadv, unsigned]
    exact load
  obtain ⟨range, read⟩ := field_deref desc fits init source hv
  refine ⟨z, source, range, fun le => read_exact (loc le) ?_⟩
  rw [ty, anno]
  exact read

/-- Reading back the target register recovers the same source integer
or floating-point bit pattern, including NaN payloads. -/
def readBack : ScalarKind → val → Option Int
  | .scalarInt k, v => observeInt k v
  | .scalarFloat f, v => (observeFloat f v).map (fun x => (x.toNat : Int))

theorem read_back {k : ScalarKind} (range : scalarRange k z) :
    readBack k (scalarDatum k z) = some z := by
  cases k with
  | scalarInt k => exact observe_int range
  | scalarFloat f =>
    have bits : 0 ≤ z ∧ z < ((2 ^ f.width : Nat) : Int) := by cases f <;> exact range
    rw [readBack, scalarDatum, observe_float.mpr rfl, Option.map_some,
      BitVec.toNat_ofInt, Int.emod_eq_of_lt bits.1 bits.2, Int.toNat_of_nonneg bits.1]

end LeanC.Native.Aggregate
