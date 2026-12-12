import LeanC.Native.ArrayElement
import LeanC.Native.FieldLifetime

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
    {ge : genv} {e : env} {m : mem} {b : block} {a ix : expr} {off : Int}

theorem PlainArray.index_range (ok : PlainArray s d n) {ce : composite_env}
    (range : Within ce (annotation first) (annotation s) off)
    (small : FitsPointer ce (annotation first)) (i : Fin n) : InRange .u64 i.val := by
  have bound := range.extent
  rw [(ok.layout ce).2.2.1] at bound
  have lower := range.nonneg
  have hd : n ≤ Heap.offset d n := by
    have h := Nat.mul_le_mul_left n (Heap.stride_pos d)
    rw [Nat.mul_one] at h
    exact h
  change intOfZ (sizeof ce (annotation first)) ≤ 18446744073709551615 at small
  change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
  omega

theorem LiveField.element_after_release (live : LiveField ge e m b first s a off bf)
    (ok : PlainArray s d n) (ty : typeof a = annotation s)
    (small : FitsPointer ge.genv_cenv (annotation first)) {before after : mem}
    (released : Mem.free_list before (blocks_of_env ge e) = some after)
    {le : temp_env} {k : IntKind} (i : Fin n) (fits : InRange k i.val) (kind : typeof ix = intType k)
    (index : ExactValue ge e le after ix (intValue k i.val)) (v : val) :
    ¬eval_expr ge e le after (indexedField d a ix) v := by
  obtain rfl := ok.full live.slice
  obtain ⟨unsigned,loc⟩ := ok.address ty (live.location le after) live.range small i fits kind index
  intro run
  have read := read_required loc run
  have mode := (Heap.layout_exact ge.genv_cenv d).2.2.2.1
  let delta := elementOffset d off i.val
  have inside : InField ge.genv_cenv (scalarExprType d) delta (zOfInt delta) := by
    unfold InField
    rw [intOfZ_zOfInt,(Heap.layout_exact _ d).1]
    have := Heap.stride_pos d
    omega
  apply live.element_revoked ok i released (zOfInt delta) .Cur .Readable inside
  change deref_loc (scalarExprType d) _ _ _ .Full v at read
  cases read with
  | deref_loc_value _ _ h load =>
    cases mode.symm.trans h
    rw [Mem.loadv,unsigned] at load
    apply (Mem.load_valid_access _ _ _ _ _ load).1
    change intOfZ (zOfInt delta) ≤ intOfZ (zOfInt delta) ∧ intOfZ (zOfInt delta) <
      intOfZ (ZArith.BinInt.Z.add (zOfInt delta) (size_chunk (scalarChunk d.kind)))
    rw [Layout.plus]
    have : 0 < intOfZ (size_chunk (scalarChunk d.kind)) :=
      CompCert4Lean.Common.Memdata.size_chunk_pos _
    omega
  | deref_loc_copy h | deref_loc_reference h => cases mode.symm.trans h

/-- Initialize any list of element positions in the enclosing block.
Every successful store writes the source value at its own position. -/
def fillArray (d : ScalarDecl) (b : block) (off : Int) (values : Fin n → Int)
    (m : mem) (indices : List (Fin n)) : Option mem :=
  indices.foldlM (fun cur i => Mem.store (scalarChunk d.kind) cur b
    (zOfInt (elementOffset d off i.val)) (scalarDatum d.kind (values i))) m

theorem LiveField.fill (live : LiveField ge e m b first s a off bf)
    (ok : PlainArray s d n) (values : Fin n → Int)
    (fits : ∀ i, scalarRange d.kind (values i)) (indices : List (Fin n)) :
    ∃ next, fillArray d b off values m indices = some next ∧
      LiveField ge e next b first s a off bf ∧
      (∀ loc delta k p, Mem.perm m loc delta k p → Mem.perm next loc delta k p) ∧
      (∀ i ∈ indices, Mem.load (scalarChunk d.kind) next b (zOfInt (elementOffset d off i.val)) =
        some (scalarDatum d.kind (values i))) ∧
      (∀ i : Fin n, i ∉ indices →
        Mem.load (scalarChunk d.kind) next b (zOfInt (elementOffset d off i.val)) =
          Mem.load (scalarChunk d.kind) m b (zOfInt (elementOffset d off i.val))) := by
  induction indices generalizing m with
  | nil => exact ⟨m,rfl,live,fun _ _ _ _ h => h,by simp,by simp⟩
  | cons j rest ih =>
    obtain ⟨mid,store,still,read⟩ := live.initialize_element ok j (fits j)
    obtain ⟨next,done,valid,kept,loads,others⟩ := ih still
    refine ⟨next,?_,valid,fun loc delta k p perm =>
      kept _ _ _ _ (Mem.perm_store_1 _ _ _ _ _ _ store loc delta k p perm),?_,?_⟩
    · unfold fillArray
      rw [List.foldlM_cons,store]
      exact done
    · intro i member
      by_cases seen : i ∈ rest
      · exact loads i seen
      obtain rfl := (List.mem_cons.mp member).resolve_right seen
      exact (others i seen).trans read
    · intro i outside
      rw [List.mem_cons,not_or] at outside
      obtain ⟨ne,absent⟩ := outside
      rw [others i absent]
      exact load_other_element (fun eq => ne (Fin.ext eq)) store

/-- The contract only needs the selected element to be initialized. -/
def ArrayEntry (slot : Nat) (first : Selection) (ce : composite_env) (a : expr)
    (d : ScalarDecl) (i : Fin n) (z : Int) (ge : genv) (e : env) (m : mem) : Prop :=
  ge.genv_cenv = ce ∧ scalarRange d.kind z ∧
  ∃ b off, PTree.get (tempId slot) e = some (b,annotation first) ∧
    coordinates ce a = some (off,.Full) ∧
    Mem.load (scalarChunk d.kind) m b (zOfInt (elementOffset d off i.val)) =
      some (scalarDatum d.kind z)

/-- A callee may extend memory with a private frame. Preserving the
old blocks is sufficient to reuse an initialized element after the call. -/
theorem ArrayEntry.unchanged {slot : Nat} {ce : composite_env} {i : Fin n} {z : Int} {after : mem}
    (init : ArrayEntry slot first ce a d i z ge e m)
    (kept : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    ArrayEntry slot first ce a d i z ge e after := by
  obtain ⟨layout,range,b,off,localVar,placed,read⟩ := init
  refine ⟨layout,range,b,off,localVar,placed,Mem.load_unchanged_on _ _ _ _ _ _ _ kept ?_ read⟩
  intro byte within
  exact Mem.perm_valid_block _ _ _ _ _ ((Mem.load_valid_access _ _ _ _ _ read).1 byte within)

variable {scope : List Type} {S : Type} [IsCType S]
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ce : composite_env} {out : Selection × expr}

theorem PathCorrect.initialize_array (cert : PathCorrect base source path u tag v ds ce out)
    (small : FitsPointer ce (annotation (root u tag v ds))) (ok : PlainArray out.1 d n)
    {initial : mem} {vars : List (ident × Ctypes.type)} {pos : Nat}
    (envEq : ge.genv_cenv = ce) (run : alloc_variables ge empty_env initial vars e m)
    (unique : (vars.map Prod.fst).Nodup)
    (slot : vars[pos]? = some (tempId base.toNat,annotation (root u tag v ds)))
    (values : Fin n → Int) (fits : ∀ i, scalarRange d.kind (values i)) :
    let blockId := frameBlock initial.nextblock pos
    ∃ off next after, coordinates ce out.2 = some (off,.Full) ∧
      fillArray d blockId off values m (List.finRange n) = some next ∧
      LiveField ge e next blockId (root u tag v ds) out.1 out.2 off .Full ∧
      Mem.free_list next (blocks_of_env ge e) = some after ∧
      (∀ loc delta k p, Mem.perm m loc delta k p → Mem.perm next loc delta k p) ∧
      ∀ i, ArrayEntry base.toNat (root u tag v ds) ce out.2 d i (values i) ge e next := by
  obtain ⟨_,_,start,slice,live⟩ := cert.live envEq small run unique slot
  obtain rfl := ok.full live.slice
  obtain ⟨next,stored,valid,kept,loaded,_⟩ := live.fill ok values fits (List.finRange n)
  obtain ⟨after,released⟩ := initialized_frame_releases run unique (fun loc delta => kept loc delta _ _)
  have measured := live.measured
  rw [envEq] at measured
  exact ⟨start,next,after,measured,stored,valid,released,kept,fun i =>
    ⟨envEq,fits i,_,start,(allocated_local run unique slot).1,measured,loaded i (by simp)⟩⟩

theorem PathCorrect.element_value (cert : PathCorrect base source path u tag v ds ce out)
    (small : FitsPointer ce (annotation (root u tag v ds))) (ok : PlainArray out.1 d n)
    {i : Fin n} {z : Int} (entry : ArrayEntry base.toNat (root u tag v ds) ce out.2 d i z ge e m) :
    InRange .u64 i.val ∧
    ∀ {le : temp_env} {ix : expr} {k : IntKind}, InRange k i.val → typeof ix = intType k →
      ExactValue ge e le m ix (intValue k i.val) →
      ExactValue ge e le m (indexedField d out.2 ix) (scalarDatum d.kind z) := by
  obtain ⟨envEq,_,loc,start,binding,coord,load⟩ := entry
  obtain ⟨x,slice,_,_,range,measured,location⟩ := cert.exact ge envEq
  rw [envEq] at measured
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans measured))
  rw [← envEq] at small
  refine ⟨ok.index_range range small i,?_⟩
  intro le ix k fits kind index
  exact ok.load cert.targetType (location binding le m) range small i fits kind index load

end LeanC.Native.Aggregate
