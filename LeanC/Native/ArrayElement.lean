import LeanC.Native.ArrayField
import LeanC.Native.PointerOffset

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
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)

variable {s first : Selection} {d : ScalarDecl} {n : Nat} {bf : bitfield}
    {ge : genv} {e : env} {le : temp_env} {m : mem} {b : block} {a ix : expr} {off : Int}

theorem PlainArray.decay (ok : PlainArray s d n) (ty : typeof a = annotation s)
    (loc : ExactLocation ge e le m a b (Ptrofs.repr (zOfInt off)) .Full) :
    ExactValue ge e le m a (.Vptr b (Ptrofs.repr (zOfInt off))) := by
  apply read_exact loc
  apply deref_loc.deref_loc_reference
  rw [ty,(ok.layout ge.genv_cenv).1]
  rfl

/-- Array decay starts at the member's byte offset inside its parent. -/
theorem array_add (ce : composite_env) (m : mem) (b : block) (d : ScalarDecl)
    (off : Int) (n i : Nat) :
    Cop.sem_binary_operation ce .Oadd (.Vptr b (Ptrofs.repr (zOfInt off))) (arrayType d n)
      (intValue .u64 i) (intType .u64) m =
      some (.Vptr b (Ptrofs.repr (zOfInt (elementOffset d off i)))) := by
  change some (val.Vptr b (Ptrofs.add (Ptrofs.repr (zOfInt off))
    (Ptrofs.mul (Ptrofs.repr (sizeof ce (scalarExprType d))) (Ptrofs.of_int64 (longWord i))))) = _
  have bytes : sizeof ce (scalarExprType d) = zOfInt (Heap.stride d) := by
    rw [← (Heap.layout_exact ce d).1,zOfInt_intOfZ]
  have cast : Ptrofs.of_int64 (longWord i) = longWord i := Int64.repr_unsigned_proof _
  rw [bytes,cast]
  change some (val.Vptr b (Ptrofs.add (Ptrofs.repr (zOfInt off))
    (CompCert4Lean.Lib.Integers.Int64.mul (longWord (Heap.stride d)) (longWord i)))) = _
  rw [long_mul,elementOffset,Heap.offset,Int.natCast_mul,Int.mul_comm (Heap.stride d : Int)]
  rw [show longWord ((i : Int) * (Heap.stride d : Int)) = Ptrofs.repr (zOfInt ((i : Int) * (Heap.stride d : Int))) from rfl,
    add_offset,intOfZ_zOfInt]

def indexedField (d : ScalarDecl) (a ix : expr) :=
  expr.Ederef (Heap.addCode d a ix) (scalarExprType d)

theorem PlainArray.address (ok : PlainArray s d n) (ty : typeof a = annotation s)
    (loc : ExactLocation ge e le m a b (Ptrofs.repr (zOfInt off)) .Full)
    (range : Within ge.genv_cenv (annotation first) (annotation s) off)
    (small : FitsPointer ge.genv_cenv (annotation first))
    {k : IntKind} (i : Fin n) (fits : InRange k i.val) (kind : typeof ix = intType k)
    (index : ExactValue ge e le m ix (intValue k i.val)) :
    let addr := Ptrofs.repr (zOfInt (elementOffset d off i.val))
    Ptrofs.unsigned addr = zOfInt (elementOffset d off i.val) ∧
    ExactLocation ge e le m (indexedField d a ix) b addr .Full := by
  have cast := int_cast k .u64 fits m
  rw [← kind,value_convert (k := .u64) rfl] at cast
  refine ⟨(range.trans (ok.element _ i)).unsigned small,Static.deref_exact _ ?_⟩
  refine binary_exact _ (ok.decay ty loc) (cast_exact _ index cast) ?_
  rw [ty,(ok.layout ge.genv_cenv).1]
  exact array_add _ _ _ _ _ _ _

theorem PlainArray.load (ok : PlainArray s d n) (ty : typeof a = annotation s)
    (loc : ExactLocation ge e le m a b (Ptrofs.repr (zOfInt off)) .Full)
    (range : Within ge.genv_cenv (annotation first) (annotation s) off)
    (small : FitsPointer ge.genv_cenv (annotation first))
    {k : IntKind} (i : Fin n) (fits : InRange k i.val) (kind : typeof ix = intType k)
    (index : ExactValue ge e le m ix (intValue k i.val)) {z : Int}
    (loaded : Mem.load (scalarChunk d.kind) m b (zOfInt (elementOffset d off i.val)) =
      some (scalarDatum d.kind z)) :
    ExactValue ge e le m (indexedField d a ix) (scalarDatum d.kind z) := by
  obtain ⟨unsigned,place⟩ := ok.address ty loc range small i fits kind index
  apply read_exact place
  apply deref_loc.deref_loc_value _ _ (Heap.layout_exact ge.genv_cenv d).2.2.2.1
  rw [Mem.loadv,unsigned]
  exact loaded

theorem element_before (d : ScalarDecl) {i j : Nat} (off : Int) (lt : i < j) :
    elementOffset d off i + intOfZ (size_chunk (scalarChunk d.kind)) ≤ elementOffset d off j := by
  have h := Nat.mul_le_mul_right (Heap.stride d) lt
  rw [Nat.succ_mul] at h
  unfold elementOffset Heap.offset
  rw [(Heap.layout_exact (PTree.empty _) d).2.2.1]
  omega

theorem load_other_element {i j : Nat} (ne : i ≠ j) {v : val} {after : mem}
    (stored : Mem.store (scalarChunk d.kind) m b (zOfInt (elementOffset d off j)) v = some after) :
    Mem.load (scalarChunk d.kind) after b (zOfInt (elementOffset d off i)) =
      Mem.load (scalarChunk d.kind) m b (zOfInt (elementOffset d off i)) := by
  refine Mem.load_store_other _ _ _ _ _ _ stored _ _ _ ?_
  right
  change intOfZ (ZArith.BinInt.Z.add (zOfInt (elementOffset d off i)) (size_chunk (scalarChunk d.kind))) ≤
    intOfZ (zOfInt (elementOffset d off j)) ∨
    intOfZ (ZArith.BinInt.Z.add (zOfInt (elementOffset d off j)) (size_chunk (scalarChunk d.kind))) ≤
    intOfZ (zOfInt (elementOffset d off i))
  rw [Layout.plus,Layout.plus,intOfZ_zOfInt,intOfZ_zOfInt]
  exact (Nat.lt_or_gt_of_ne ne).imp (element_before d off) (element_before d off)

end LeanC.Native.Aggregate
