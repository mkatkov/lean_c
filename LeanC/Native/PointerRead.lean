import LeanC.Native.HeapScalar

namespace LeanC.Native.Heap
open LeanC.Native.Aggregate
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
    {p : expr} {v : val} {h : CHeap scalarTarget} {ids : Blocks} {d : ScalarDecl} {n z : Int}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {i : Fin n.toNat}

theorem read_iff (d : ScalarDecl) (ptr : ExactValue ge e le m p (.Vptr b ofs)) :
    eval_expr ge e le m (.Ederef p (scalarExprType d)) v ↔
    Mem.load (scalarChunk d.kind) m b (Ptrofs.unsigned ofs) = some v := by
  have loc := Static.deref_exact (scalarExprType d) ptr
  have mode := (layout_exact ge.genv_cenv d).2.2.2.1
  constructor
  · intro ev
    cases read_required loc ev with
    | deref_loc_reference h | deref_loc_copy h => cases mode.symm.trans h
    | deref_loc_value _ _ h load =>
      cases mode.symm.trans h
      exact load
  · intro load
    exact (read_exact loc (.deref_loc_value _ _ mode load) _).mpr rfl

theorem need_permission (d : ScalarDecl) (ptr : ExactValue ge e le m p (.Vptr b ofs))
    (run : eval_expr ge e le m (.Ederef p (scalarExprType d)) v) :
    Mem.perm m b (Ptrofs.unsigned ofs) .Cur .Readable ∧
      intOfZ (align_chunk (scalarChunk d.kind)) ∣ intOfZ (Ptrofs.unsigned ofs) := by
  have access := Mem.load_valid_access _ _ _ _ _ ((read_iff d ptr).mp run)
  refine ⟨access.1 _ ?_, Layout.divides access.2⟩
  have pos : 0 < intOfZ (size_chunk (scalarChunk d.kind)) :=
    CompCert4Lean.Common.Memdata.size_chunk_pos _
  change intOfZ (Ptrofs.unsigned ofs) ≤ intOfZ (Ptrofs.unsigned ofs) ∧ intOfZ (Ptrofs.unsigned ofs) <
    intOfZ (ZArith.BinInt.Z.add (Ptrofs.unsigned ofs) (size_chunk (scalarChunk d.kind)))
  rw [Layout.plus]
  omega

theorem null_unreadable (ty : Ctypes.type) (ptr : ExactValue ge e le m p Vnullptr) (v : val) :
    ¬eval_expr ge e le m (.Ederef p ty) v := by
  intro run
  cases run with
  | eval_Elvalue _ _ _ _ _ loc _ =>
    cases loc with
    | eval_Ederef _ _ _ _ eval => cases (ptr _).mp eval

theorem dead_unreadable (d : ScalarDecl) (gone : Dead m b)
    (ptr : ExactValue ge e le m p (.Vptr b ofs)) (v : val) :
    ¬eval_expr ge e le m (.Ederef p (scalarExprType d)) v :=
  fun run => gone _ _ _ (need_permission d ptr run).1

theorem misaligned_unreadable (d : ScalarDecl) (ptr : ExactValue ge e le m p (.Vptr b ofs))
    (bad : ¬ intOfZ (align_chunk (scalarChunk d.kind)) ∣ intOfZ (Ptrofs.unsigned ofs)) (v : val) :
    ¬eval_expr ge e le m (.Ederef p (scalarExprType d)) v :=
  fun run => bad (need_permission d ptr run).2

theorem Realizes.one_past_unreadable (world : Realizes h ids m) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (ptr : ExactValue ge e le m p (.Vptr (ids ref.id) (sizeWord (offset d n.toNat)))) (v : val) :
    ¬eval_expr ge e le m (.Ederef p (scalarExprType d)) v := by
  intro run
  have out := (((world.live _ _ ref.live).permission _ _ _).mp (need_permission d ptr run).1).2
  rw [world.unsigned ref (Nat.le_refl _), intOfZ_zOfInt] at out
  exact Int.lt_irrefl _ out

theorem Realizes.read (world : Realizes h ids m) (init : Initialized ids m ref i z)
    (ptr : ExactValue ge e le m p (.Vptr (ids ref.id) (sizeWord (offset d i.val)))) :
    ExactValue ge e le m (.Ederef p (scalarExprType d)) (scalarDatum d.kind z) := by
  intro v
  rw [read_iff d ptr, world.unsigned ref (Nat.le_of_lt i.isLt), init.load, Option.some.injEq]
  exact eq_comm

/-- The same address can occur in many slots. Once its generation is
retired, no scalar load can succeed through any of those aliases. -/
theorem Realizes.stale (world : Realizes h ids m) {generation : Nat} (past : generation < h.nextId)
    (gone : h.lookup generation = none) (d : ScalarDecl)
    (ptr : ExactValue ge e le m p (.Vptr (ids generation) ofs)) (v : val) :
    ¬eval_expr ge e le m (.Ederef p (scalarExprType d)) v :=
  dead_unreadable d (world.retired generation past gone) ptr v

end LeanC.Native.Heap
