import LeanC.Native.FrameBudget
import LeanC.Native.HeapScalar

namespace LeanC.Native.Parameters
open LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Clight
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.Memdata (size_chunk)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A scalar actual value paired with its destination in the frame.
Floating values use IEEE bits, including NaN payloads. -/
structure Binding where
  id : ident
  decl : ScalarDecl
  value : Int
  valid : scalarRange decl.kind value

def Binding.type (p : Binding) := scalarExprType p.decl
def Binding.datum (p : Binding) := scalarDatum p.decl.kind p.value
def Binding.chunk (p : Binding) := scalarChunk p.decl.kind
def formals (ps : List Binding) := ps.map fun p => (p.id,p.type)
def actuals (ps : List Binding) := ps.map Binding.datum

variable {g : genv} {e : env} {ps : List Binding} {m next initial : mem}

structure Bound (g : genv) (e : env) (ps : List Binding) (m next : mem) : Prop where
  exact : ∀ last, bind_parameters g e m (formals ps) (actuals ps) last ↔ last = next
  permission : ∀ b ofs k p, Mem.perm next b ofs k p ↔ Mem.perm m b ofs k p
  preserves : ∀ P : block → Z → Prop,
    (∀ a ∈ ps, ∀ b, PTree.get a.id e = some (b,a.type) → ∀ off, ¬P b off) →
    Mem.unchanged_on P m next
  reads : ∀ a ∈ ps, ∃ b, PTree.get a.id e = some (b,a.type) ∧
    Mem.load a.chunk next b .Z0 = some a.datum

def Separate (e : env) :=
  ∀ i j b t u, PTree.get i e = some (b,t) → PTree.get j e = some (b,u) → i = j

def WritableSlots (e : env) (m : mem) (ps : List Binding) :=
  ∀ a ∈ ps, ∃ b, PTree.get a.id e = some (b,a.type) ∧ Mem.valid_access m a.chunk b .Z0 Writable

private theorem assign_iff (a : Binding) (g : genv) (b : block) (last : mem) :
    assign_loc g.genv_cenv a.type m b Ptrofs.zero .Full a.datum last ↔
    Mem.store a.chunk m b .Z0 a.datum = some last := by
  have mode := (Heap.layout_exact g.genv_cenv a.decl).2.2.2.1
  constructor
  · intro h
    generalize a.datum = v at h ⊢
    cases h with
    | assign_loc_value _ _ _ used store =>
      cases mode.symm.trans used
      exact store
    | assign_loc_copy _ _ _ _ bad => cases mode.symm.trans bad
  · intro h
    exact .assign_loc_value _ _ _ mode h

/-- Bind scalars in declaration order. Later writes must leave the
values of all earlier parameters intact. -/
theorem bind (unique : (ps.map Binding.id).Nodup) (apart : Separate e)
    (writable : WritableSlots e m ps) (g : genv) : ∃ next, Bound g e ps m next := by
  induction ps generalizing m with
  | nil =>
    refine ⟨m,?_,fun _ _ _ _ => Iff.rfl,fun _ _ => Mem.unchanged_on_refl _ _,by simp⟩
    intro last
    constructor
    · intro h; cases h; rfl
    · rintro rfl; exact .nil _
  | cons a rest ih =>
    obtain ⟨absent,nodup⟩ := List.nodup_cons.mp unique
    obtain ⟨b,found,access⟩ := writable a (.head _)
    obtain ⟨mid,store⟩ := Mem.valid_access_store _ _ _ _ a.datum access
    have tail : WritableSlots e mid rest := by
      intro item here
      obtain ⟨loc,lookup,write⟩ := writable item (.tail _ here)
      exact ⟨loc,lookup,Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ write⟩
    obtain ⟨last,more⟩ := ih nodup tail
    refine ⟨last,?_,?_,?_,?_⟩
    · intro out
      constructor
      · intro h
        cases h with
        | cons _ _ _ _ _ _ _ _ _ lookup assigned bound =>
          cases (Prod.mk.inj (Option.some.inj (found.symm.trans lookup))).1
          have nextEq := (assign_iff a g b _).mp assigned
          cases Option.some.inj (store.symm.trans nextEq)
          exact (more.exact _).mp bound
      · rintro rfl
        exact .cons _ _ _ _ _ _ _ _ _ found ((assign_iff a g b _).mpr store) ((more.exact _).mpr rfl)
    · intro loc off k p
      exact (more.permission _ _ _ _).trans
        ⟨Mem.perm_store_2 _ _ _ _ _ _ store _ _ _ _,Mem.perm_store_1 _ _ _ _ _ _ store _ _ _ _⟩
    · intro P outside
      exact Mem.unchanged_on_trans _ _ _ _
        (Mem.store_unchanged_on _ _ _ _ _ _ _ store (fun i _ => outside a (.head _) b found i))
        (more.preserves P (fun p h => outside p (.tail _ h)))
    · intro item here
      cases here with
      | tail _ present => exact more.reads _ present
      | head =>
        have unchanged : Mem.unchanged_on (fun loc _ => loc = b) mid last := by
          apply more.preserves
          rintro p hp loc lookup _ rfl
          exact absent (List.mem_map.mpr ⟨p,hp,apart _ _ _ _ _ lookup found⟩)
        refine ⟨_,found,Mem.load_unchanged_on _ _ _ _ _ _ _ unchanged (fun _ _ => rfl) ?_⟩
        rw [Mem.load_store_same _ _ _ _ _ _ store]
        exact congrArg some (scalar_roundtrip a.valid)


theorem Bound.read (init : Bound g e ps m next) {a : Binding} (member : a ∈ ps) (le : temp_env) :
    ExactValue g e le next (localPlace a.id a.type) a.datum := by
  obtain ⟨_,lookup,load⟩ := init.reads _ member
  exact read_exact (exact_local _ _ _ _ lookup)
    (.deref_loc_value _ _ (Heap.layout_exact g.genv_cenv a.decl).2.2.2.1 load)

theorem Bound.no_growth (init : Bound g e ps m next) : Extra m next 0 := by
  intro bytes unique all
  apply Extra.same m bytes unique
  intro loc here
  have h := all loc here
  exact ⟨(init.permission _ _ _ _).mp h.1,h.2⟩

theorem names (ps : List Binding) :
    (formals ps).map Prod.fst = ps.map Binding.id := by
  simp [formals,Function.comp_def]

private theorem separate (alloc : alloc_variables g empty_env initial (formals ps) e m)
    (unique : (ps.map Binding.id).Nodup) : Separate e := by
  rw [← names] at unique
  intro i j b t u left right
  obtain ⟨x,l,hx⟩ := allocated_index alloc unique left
  obtain ⟨y,r,hy⟩ := allocated_index alloc unique right
  cases frameBlock_injective (hx.symm.trans hy)
  exact (Prod.mk.inj (Option.some.inj (l.symm.trans r))).1

theorem writable (alloc : alloc_variables g empty_env initial (formals ps) e m)
    (unique : (ps.map Binding.id).Nodup) : WritableSlots e m ps := by
  rw [← names] at unique
  intro a member
  have decl : (a.id,a.type) ∈ formals ps := List.mem_map.mpr ⟨a,member,rfl⟩
  obtain ⟨i,atSlot⟩ := List.mem_iff_getElem?.mp decl
  obtain ⟨found,_,range⟩ := allocated_local alloc unique atSlot
  refine ⟨_,found,?_,Static.divisible (Int.dvd_zero _)⟩
  intro off inside
  apply (range off _ _).mpr
  have layout := Heap.layout_exact g.genv_cenv a.decl
  change 0 ≤ intOfZ off ∧ intOfZ off < intOfZ (ZArith.BinInt.Z.add .Z0 (size_chunk (scalarChunk a.decl.kind))) at inside
  rw [Layout.plus,show intOfZ .Z0 = 0 from rfl,Int.zero_add] at inside
  unfold Binding.type
  rw [layout.1,← layout.2.2.1]
  exact inside

/-- An initialized scalar parameter frame and its release. The body
may read every parameter directly. The exit here is for a body with
no intervening memory changes. -/
structure Frame (g : genv) (ps : List Binding) (initial : mem) (e : env) (m next after : mem) : Prop where
  unique : (ps.map Binding.id).Nodup
  alloc : alloc_variables g empty_env initial (formals ps) e m
  bound : Bound g e ps m next
  free : Mem.free_list next (blocks_of_env g e) = some after

theorem frame_exists (g : genv) (initial : mem) (unique : (ps.map Binding.id).Nodup) :
    ∃ e m next after, Frame g ps initial e m next after := by
  obtain ⟨e,m,allocated⟩ := allocate_frame g empty_env initial (formals ps)
  obtain ⟨next,init⟩ := bind unique (separate allocated unique) (writable allocated unique) g
  obtain ⟨after,free⟩ := initialized_frame_releases (initialized := next) allocated
    (by rw [names]; exact unique) (fun b ofs => (init.permission b ofs _ _).mpr)
  exact ⟨e,m,next,after,unique,allocated,init,free⟩

variable {after : mem}

theorem Frame.space (h : Frame g ps initial e m next after) :
    Extra initial next (frameBytes g (formals ps)) ∧ Extra initial after 0 :=
  ⟨(Extra.frame h.alloc).trans h.bound.no_growth,
    Extra.released h.alloc (by rw [names]; exact h.unique) h.bound.no_growth h.free⟩

theorem Frame.preserves (h : Frame g ps initial e m next after) :
    Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial after := by
  have unique : ((formals ps).map Prod.fst).Nodup := by rw [names]; exact h.unique
  apply Mem.unchanged_on_trans _ _ next _ _ (frame_release_unchanged h.alloc unique h.free)
  apply Mem.unchanged_on_trans _ _ m _ (Static.preserves_entry h.alloc _) _
  apply h.bound.preserves
  intro a _ b found _
  obtain ⟨n,_,rfl⟩ := allocated_index h.alloc unique found
  exact frame_fresh initial n


/-- A scalar parameter is initialized at its declared type. An integer
uses the range proof supplied at construction. A float stores its bits
without any arithmetic conversion. -/
def Binding.input (id : ident) : (d : ScalarDecl) → d.Input → Binding
  | .integer k, x => ⟨id,.integer k,x.val,x.property⟩
  | .floating fmt, bits => ⟨id,.floating fmt,bits.toNat,by
      cases fmt <;> exact ⟨Int.natCast_nonneg _,Int.ofNat_lt.mpr bits.isLt⟩⟩

theorem Binding.input_formal (id : ident) (d : ScalarDecl) (v : d.Input) :
    ((input id d v).id,(input id d v).type) = (id,scalarExprType d) := by
  cases d <;> rfl

section
variable {K : Type} (decl : K → ScalarDecl) {ks : List K}

/-- Both integer prototypes and heterogeneous scalar prototypes use
the same position, declaration and initialization in the frame. -/
def frameBindings : {ks : List K} →
    ((j : Fin ks.length) → (decl (ks.get j)).Input) → Nat → List Binding
  | [], _, _ => []
  | k :: ks, vals, start =>
    Binding.input (tempId start) (decl k) (vals 0) ::
      frameBindings (ks := ks) (fun j => vals j.succ) (start+1)

def frameLocals : List K → Nat → List (ident × Ctypes.type)
  | [], _ => []
  | k :: rest, start => (tempId start,scalarExprType (decl k)) :: frameLocals rest (start+1)

def frameSize (ks : List K) := ks.foldr (fun k n => Heap.stride (decl k) + n) 0

theorem frame_formals (vals : (j : Fin ks.length) → (decl (ks.get j)).Input) (start : Nat) :
    formals (frameBindings decl vals start) = frameLocals decl ks start := by
  induction ks generalizing start with
  | nil => rfl
  | cons k ks ih =>
    exact congr (congrArg List.cons (Binding.input_formal (tempId start) (decl k) (vals 0)))
      (ih (fun j => vals j.succ) (start+1))

theorem frame_types (ks : List K) (start : Nat) :
    (frameLocals decl ks start).map Prod.snd = ks.map (fun k => scalarExprType (decl k)) := by
  induction ks generalizing start with
  | nil => rfl
  | cons k ks ih => exact congrArg (List.cons (scalarExprType (decl k))) (ih _)

theorem frame_names (ks : List K) (start : Nat) :
    ((frameLocals decl ks start).map Prod.fst).Nodup ∧
    ∀ n, tempId n ∈ (frameLocals decl ks start).map Prod.fst → start ≤ n := by
  induction ks generalizing start with
  | nil => exact ⟨.nil,fun _ h => by cases h⟩
  | cons k ks ih =>
    obtain ⟨unique,later⟩ := ih (start+1)
    refine ⟨List.nodup_cons.mpr ⟨fun h => Nat.not_succ_le_self _ (later _ h),unique⟩,?_⟩
    intro n h
    rcases List.mem_cons.mp h with eq|mem
    · exact Nat.le_of_eq (tempId_injective eq).symm
    exact Nat.le_of_succ_le (later _ mem)

theorem frame_size (g : genv) (ks : List K) (start : Nat) :
    frameBytes g (frameLocals decl ks start) = frameSize decl ks := by
  induction ks generalizing start with
  | nil => rfl
  | cons k ks ih =>
    simp only [frameLocals,frameBytes,List.map_cons,List.sum_cons]
    have tail := ih (start+1)
    unfold frameBytes at tail
    rw [tail]
    change _ + _ = Heap.stride (decl k) + frameSize decl ks
    rw [(Heap.layout_exact g.genv_cenv (decl k)).1]
    rfl

theorem frame_member (vals : (j : Fin ks.length) → (decl (ks.get j)).Input)
    (j : Fin ks.length) (start : Nat) :
    Binding.input (tempId (start+j.val)) (decl (ks.get j)) (vals j) ∈ frameBindings decl vals start := by
  induction ks generalizing start with
  | nil => exact Fin.elim0 j
  | cons k ks ih =>
    cases j using Fin.cases with
    | zero => exact .head _
    | succ j =>
      rw [show start + j.succ.val = start + 1 + j.val by simp [Nat.add_assoc,Nat.add_comm 1]]
      exact .tail _ (ih (fun i => vals i.succ) j _)

end

private theorem input_run {P : genv → env → temp_env → mem → Prop}
    (id : ident) (t : ScalarDecl) (v : t.Input)
    (read : ∀ {g e le m}, P g e le m →
      let b := Binding.input id t v
      ExactValue g e le m (localPlace b.id b.type) b.datum) :
    ScalarRunIn P (localPlace id (scalarExprType t)) t (t.observe (t.inputValue v)) := by
  cases t with
  | integer k => exact ⟨v.property,fun h => read h⟩
  | floating fmt =>
    refine ⟨v,rfl,fun h => ?_⟩
    have exactBits := read h
    change ExactValue _ _ _ _ _ (floatValue fmt (BitVec.ofInt fmt.width (v.toNat : Int))) at exactBits
    erw [BitVec.ofInt_natCast,BitVec.ofNat_toNat,BitVec.setWidth_eq] at exactBits
    exact exactBits


/-- Each parameter read uses the value bound at its original position.
The same premise supplies all reads of that parameter in the expression. -/
theorem read_input {ds : List ScalarDecl} (args : ScalarDecl.Arguments ds) (j : Fin ds.length) :
    let d := ds.get j
    ScalarRunIn (fun g e _ m => ∃ before, Bound g e (frameBindings id args 0) before m)
      (localPlace (tempId j.val) (scalarExprType d)) d (d.observe (d.inputValue (args j))) := by
  apply input_run
  rintro _ _ _ _ ⟨_,bound⟩
  have member := frame_member id args j 0
  rw [Nat.zero_add] at member
  exact bound.read member _

end LeanC.Native.Parameters
