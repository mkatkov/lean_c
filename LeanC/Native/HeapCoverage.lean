import LeanC.Native.HeapContents
import LeanC.Native.FrameAllocation

/-!
Construct target witnesses for arbitrary valid heap generations. The
construction describes a possible input memory. It does not charge the
expression for creating its own pre-existing inputs.
-/
namespace LeanC.Native.Heap
open LeanC.Clight LeanC.Native.Aggregate
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Foundation.Numbers.Rocq.Coq

private theorem advance (b : block) (i : Nat) :
    frameBlock b (i+1) = PArith.BinPos.Pos.succ (frameBlock b i) := by
  induction i generalizing b with
  | zero => rfl
  | succ i ih => exact ih _

variable {Ty : Type u} {target : CAllocationTarget Ty} {h : CHeap target}

private def slot (h : CHeap target) (i : Nat) (m : mem) (b : block) : Prop :=
  Mem.valid_block m b ∧
  (∀ r, h.lookup i = some r → Region m b (payload target r)) ∧
  (h.lookup i = none → Dead m b)

private theorem nextAfterGrant {ge args m tr v after}
    (grant : extcall_malloc_sem ge args m tr v after) :
    after.nextblock = PArith.BinPos.Pos.succ m.nextblock := by
  cases grant with
  | extcall_malloc_sem_intro _ _ _ _ _ alloc store =>
    exact (Mem.nextblock_store _ _ _ _ _ _ store).trans (Mem.nextblock_alloc _ _ _ _ _ alloc)

private theorem nextSlot (ge : Senv.t) (h : CHeap target) (limit : target.sizeMax ≤ 18446744073709551615)
    (i : Nat) (m : mem) :
    ∃ after, after.nextblock = PArith.BinPos.Pos.succ m.nextblock ∧
      Mem.unchanged_on (Other m.nextblock) m after ∧ slot h i after m.nextblock := by
  cases found : h.lookup i with
  | none =>
    -- A retired generation has an identity but no accessible bytes.
    generalize alloc : Mem.alloc m .Z0 .Z0 = pair
    obtain ⟨after,b⟩ := pair
    have eq := Mem.alloc_result _ _ _ _ _ alloc
    subst b
    refine ⟨after,Mem.nextblock_alloc _ _ _ _ _ alloc,
      Mem.alloc_unchanged_on _ _ _ _ _ _ alloc,
      Mem.valid_new_block _ _ _ _ _ alloc,?_,?_⟩
    · intro r bad
      rw [found] at bad
      contradiction
    intro _ off k p perm
    have range := Mem.perm_alloc_3 _ _ _ _ _ alloc _ _ _ perm
    change 0 ≤ intOfZ off ∧ intOfZ off < 0 at range
    omega
  | some r =>
    obtain ⟨p⟩ := h.valid i r found
    have fits : payload target r ≤ 18446744073709551615 := by
      rw [payload_eq p]
      exact Nat.le_trans p.fits limit
    obtain ⟨after,grant,region,same,_⟩ := malloc ge m _ fits
    refine ⟨after,?_,same,region.valid,?_,?_⟩
    · exact nextAfterGrant grant
    · intro other eq
      cases Option.some.inj (eq.symm.trans found)
      exact region
    · intro bad
      rw [found] at bad
      contradiction

/-- All current and retired generations receive distinct identities.
The chosen mapping works simultaneously for every live handle. -/
theorem realizeHeap (ge : Senv.t) (initial : mem) (h : CHeap target)
    (limit : target.sizeMax ≤ 18446744073709551615) :
    ∃ m, Realizes h (frameBlock initial.nextblock) m := by
  let ids := frameBlock initial.nextblock
  have build (n : Nat) :
      ∃ m : mem, m.nextblock = ids n ∧ ∀ i, i < n → slot h i m (ids i) := by
    induction n with
    | zero => exact ⟨initial,rfl,fun _ lt => False.elim (Nat.not_lt_zero _ lt)⟩
    | succ n ih =>
      obtain ⟨m,next,earlier⟩ := ih
      obtain ⟨after,inc,same,new⟩ := nextSlot ge h limit n m
      refine ⟨after,?_,?_⟩
      · rw [inc,next]
        exact (advance _ _).symm
      intro i lt
      by_cases last : i = n
      · subst i
        rw [← next]
        exact new
      have apart : ids i ≠ m.nextblock := by
        rw [next]
        exact fun eq => last (frameBlock_injective eq)
      obtain ⟨valid,live,dead⟩ := earlier i (by omega)
      exact ⟨Mem.valid_block_unchanged_on _ _ _ _ same valid,
        fun r found => (live r found).other same apart,
        fun gone off k p perm => dead gone off k p
          ((same.unchanged_on_perm _ _ _ _ apart valid).mpr perm)⟩
  obtain ⟨m,_,built⟩ := build h.nextId
  exact ⟨m,fun i lt => (built i lt).1,fun _ _ _ _ eq => frameBlock_injective eq,
    fun i r found => (built i (CDynamicMemoryBlock.id_lt_next (heap := h) (r := r) ⟨i,found⟩)).2.1 r found,
    fun i lt => (built i lt).2.2⟩

variable {heap : CHeap scalarTarget} {ids : Blocks} {m : mem} {contents : Contents}

private def liveCells (h : CHeap scalarTarget) : List (Nat × Nat) :=
  (List.range h.nextId).flatMap fun g =>
    match h.lookup g with
    | some r => (List.range r.count.toNat).map fun j => (g,j)
    | none => []

private theorem liveCell {d : ScalarDecl} {n : Int} (ref : CDynamicMemoryBlock heap ⟨d,n⟩)
    (j : Fin n.toNat) : (ref.id,j.val) ∈ liveCells heap := by
  refine List.mem_flatMap.mpr ⟨ref.id,List.mem_range.mpr ref.id_lt_next,?_⟩
  rw [ref.live]
  exact List.mem_map.mpr ⟨j.val,List.mem_range.mpr j.isLt,rfl⟩

/-- Initialize precisely the known live cells, in any enumeration order.
Reusing Agrees.initialize keeps every earlier disjoint write intact. -/
theorem realizeContents (world : Realizes heap ids m) (ok : ValidContents heap contents) :
    ∃ after, Realizes heap ids after ∧ Agrees heap contents ids after := by
  have fill (cells : List (Nat × Nat)) :
      ∃ after done, Realizes heap ids after ∧ Agrees heap done ids after ∧
        ∀ {d : ScalarDecl} {n : Int} (r : CDynamicMemoryBlock heap ⟨d,n⟩) (j : Fin n.toNat) {z},
          (r.id,j.val) ∈ cells → contents r.id j.val = some z → done r.id j.val = some z := by
    induction cells with
    | nil => exact ⟨m,fun _ _ => none,world,Agrees.empty,by intros; contradiction⟩
    | cons cell tail ih =>
      obtain ⟨before,done,w,agree,prior⟩ := ih
      by_cases needed : ∃ (d : ScalarDecl) (n : Int) (ref : CDynamicMemoryBlock heap ⟨d,n⟩)
          (i : Fin n.toNat) (z : Int), (ref.id,i.val) = cell ∧ contents ref.id i.val = some z
      · obtain ⟨d,n,ref,i,z,rfl,known⟩ := needed
        obtain ⟨after,_,next,new⟩ := agree.initialize w ref i (ok ref i known)
        refine ⟨after,_,next,new,?_⟩
        intro d' n' r j x member entry
        unfold write
        split
        · rename_i same
          rw [same.1,same.2,known] at entry
          exact entry
        · rename_i different
          exact prior r j ((List.mem_cons.mp member).resolve_left
            (fun eq => different (Prod.mk.inj eq))) entry
      · refine ⟨before,done,w,agree,?_⟩
        intro d n r j x member entry
        exact prior r j ((List.mem_cons.mp member).resolve_left
          (fun eq => needed ⟨d,n,r,j,x,eq,entry⟩)) entry
  obtain ⟨after,_,w,agree,all⟩ := fill (liveCells heap)
  exact ⟨after,w,fun {_ _} r i {_} known => agree r i (all r i (liveCell r i) known)⟩

/-- A necessary and sufficient source criterion for a simultaneous
memory witness. Includes every generation, even those not read by the
current expression. The allocation identities are fixed independently
of the stored values. -/
theorem contents_iff (ge : Senv.t) (initial : mem) :
    ValidContents heap contents ↔
      ∃ m, Realizes heap (frameBlock initial.nextblock) m ∧
        Agrees heap contents (frameBlock initial.nextblock) m := by
  constructor
  · intro ok
    obtain ⟨_,world⟩ := realizeHeap ge initial heap (Nat.le_refl _)
    exact realizeContents world ok
  · rintro ⟨_,_,agree⟩
    exact fun {_ _} r i {_} known => (agree r i known).range

end LeanC.Native.Heap
