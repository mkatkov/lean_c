import LeanC.Native.CallStore
import LeanC.Native.PointerConstruction

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall LeanC.Native.Aggregate
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.Memdata (size_chunk)
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r dst : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

namespace Heap

/-- A temporary callee frame can change the memory's next block.
Previously allocated generations keep their identities, permissions
and size headers, including the absence of access to retired ones. -/
theorem Realizes.kept {P : block → Prop} {h : CHeap scalarTarget} {ids : Blocks} {m after : mem}
    (world : Realizes h ids m)
    (same : Mem.unchanged_on (fun b _ => P b) m after)
    (stable : ∀ i, i < h.nextId → P (ids i)) :
    Realizes h ids after where
  valid j lt := Mem.valid_block_unchanged_on _ _ _ _ same (world.valid j lt)
  distinct := world.distinct
  live j req found := by
    have old := world.live j req found
    have saved := stable j (CDynamicMemoryBlock.id_lt_next (heap := h) (r := req) ⟨j,found⟩)
    refine ⟨old.fits,Mem.valid_block_unchanged_on _ _ _ _ same old.valid,?_,?_⟩
    · exact fun off k p => (same.unchanged_on_perm _ off k p saved old.valid).symm.trans
        (old.permission off k p)
    · exact Mem.load_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => saved) old.size
  retired j lt gone off k p perm := world.retired j lt gone off k p
    ((same.unchanged_on_perm _ off k p (stable j lt) (world.valid j lt)).mpr perm)

theorem Realizes.unchanged {h : CHeap scalarTarget} {ids : Blocks} {m after : mem}
    (world : Realizes h ids m)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    Realizes h ids after :=
  world.kept same world.valid

theorem Agrees.kept {P : block → Prop} {h : CHeap scalarTarget} {ids : Blocks}
    {m after : mem} {contents : Contents} (agree : Agrees h contents ids m)
    (same : Mem.unchanged_on (fun b _ => P b) m after)
    (stable : ∀ i, i < h.nextId → Mem.valid_block m (ids i) → P (ids i)) :
    Agrees h contents ids after := by
  intro _ _ ref i z known
  have init := agree ref i known
  refine ⟨init.range,Mem.load_unchanged_on _ _ _ _ _ _ _ same ?_ init.load⟩
  intro byte within
  exact stable ref.id ref.id_lt_next
    (Mem.perm_valid_block _ _ _ _ _ ((Mem.load_valid_access _ _ _ _ _ init.load).1 byte within))

theorem Agrees.unchanged {h : CHeap scalarTarget} {ids : Blocks} {m after : mem} {contents : Contents}
    (agree : Agrees h contents ids m)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    Agrees h contents ids after :=
  Agrees.kept agree same (fun _ _ old => old)

namespace Pointer

theorem Ready.preserved {d : ScalarDecl}
    {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)} {p : Pointer d ptr}
    {h : CHeap scalarTarget} {len : Int} {ref : CDynamicMemoryBlock h ⟨d,len⟩}
    {b : IntegerBindings} {ids : Blocks} {start le m mid after}
    (ready : Ready p (b.inScope scope) ids ref start le m)
    (world : Realizes h ids after)
    (kept : ∀ other, other ≠ tempId scope.length → PTree.get other mid = PTree.get other le) :
    Ready p (b.inScope scope) ids ref start mid after where
  world := world
  ints j t z found := (kept _ (b.fresh scope j t z found)).trans (ready.ints j t z found)
  base := atRoot_map₂ ready.base (freshResult p b).1 (fun _ h ne => (kept _ ne).trans h)

/-- A callee preserves both the pointer variable and the integer inputs
to all of its displacement tests. -/
theorem Ready.unchanged {d : ScalarDecl}
    {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)} {p : Pointer d ptr}
    {h : CHeap scalarTarget} {len : Int} {ref : CDynamicMemoryBlock h ⟨d,len⟩}
    {b : IntegerBindings} {ids : Blocks} {start le m mid after}
    (ready : Ready p (b.inScope scope) ids ref start le m)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after)
    (kept : ∀ other, other ≠ tempId scope.length → PTree.get other mid = PTree.get other le) :
    Ready p (b.inScope scope) ids ref start mid after :=
  ready.preserved (ready.world.unchanged same) kept

def callLayouts : program := ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩

def callBlocks (scope : List Type) (body : Body k r x y) :=
  frameBlock (IntegerCall.initial body (tempId (scope.length+1)) callLayouts).nextblock


namespace PreparedCallStore
variable {dest : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {path : Pointer (.integer (.fixed dst)) dest}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩} {first : I → Nat}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store]

/-- The right operand runs first. All pointer tests then see their
original inputs and the same live generations and known cells. -/
def assignAt (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (id : ident) (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhsAt size extras dst id tick).KeepsLimits := by intro _ _ _ _ ok; exact ok) :=
  (h.call.asRhsAt size extras dst id tick).thenUse (.deref dest) h.store.resources
    path.storeCode (testedCosts path.testsBound)
    (fun src write => src = .deref dest ∧ write = path.storeCode ∧
      ∀ i, ∃ n, EvalIn ((bindings i).inScope scope) (len i).toNat (first i) path (element i).val n)
    ⟨rfl,rfl,fun i => ⟨_,(h.store.defined.run i).choose_spec.inScope⟩⟩
    (fun i _ _ _ le m => Ready path ((bindings i).inScope scope) (ids i) (out i) (first i) le m ∧
      Agrees (heap i) (contents i) (ids i) m)
    (fun i => convertInt dst (y i))
    (fun i le m tr last after =>
      let z := convertInt dst (y i)
      tr = E0 ∧ last = le ∧ Store (ids i) m (out i) (element i) z after ∧
        Ready path ((bindings i).inScope scope) (ids i) (out i) (first i) last after ∧
        Agrees (heap i) (h.updated i).contents (ids i) after ∧
        read? (h.updated i).contents (out i) (element i).val = some z)
    tick limits (by
      rintro i xi ge fn cont e le m ⟨ready,agree⟩ tr mid changed z result range raw held cast
      obtain ⟨_,same,_,kept,rfl⟩ := h.call.assignedAt size extras id tick result
      have ev := (h.store.defined.run i).choose_spec.inScope
      let target : Destination (.integer (.fixed dst)) :=
        ⟨heap i,len i,out i,element i,contents i,ids i⟩
      obtain ⟨after,_,stored,valid,updated,_,_,steps,step⟩ :=
        Pointer.assign (dest := target) (z := convertInt dst (y i)) ev
          (ready.unchanged same kept) (agree.unchanged same) range held cast xi fn cont
      exact ⟨rfl,Executes.guardedStore (ctx := ctx) (extras := extras) steps ev.bounds.2.2 stored step
        ⟨rfl,rfl,stored,valid,updated,(h.store.written i (convert_range dst (y i))).2⟩ _⟩)

def assign (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok) :=
  h.assignAt size extras (tempId (scope.length+1)) ids tick limits

theorem covered
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras (fun _ => callBlocks scope body) tick limits).Covered := by
  refine ⟨h.call.arg.domain,?_⟩
  intro i
  let id := tempId (scope.length+1)
  let g := globalenv (linked body id callLayouts)
  let start := IntegerCall.initial body id callLayouts
  obtain ⟨m,world,agree⟩ := (contents_iff (Genv.to_senv g.genv_genv) start).mp (h.store.valid i)
  obtain ⟨le,ready⟩ := h.store.defined.ready i world
  exact ⟨Main.noProviders,g,empty_env,le,m,
    ⟨IntegerCall.resolves body callLayouts (PTree.gempty _ _),ready.ints⟩,ready,agree⟩

def storeReload (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (checked : h.store.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked (h.assign size extras (fun _ => callBlocks scope body) tick limits)
    (((h.reload checked.second).assign size extras).atInputs (fun i => (i,callBlocks scope body)))
    (h.covered size extras tick limits)
    (by
      rintro i xi ge e le m _ _ _ _ ⟨_,_,_,_,_,_,_,_,_,ready,agree,_⟩
      exact ⟨ready,agree⟩)
    tick keeps

namespace ThenReadAt

variable {p q : IntKind} {z result : I → Int} {ref : Callee scope p q}
    {addr : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {next : Pointer (.integer (.fixed dst)) addr} {otherLen : I → Int}
    {other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩}
    {origin : I → Nat} {cell : ∀ i, Fin (otherLen i).toNat} {fn : Body p q z result}
    {h : PreparedCallStore ctx path out first element contents tree bindings x callee body}
    (use : h.ThenReadAt next other origin cell ref fn)

def ids (use : h.ThenReadAt next other origin cell ref fn) (_ : I) :=
  frameBlock (use.linked.initial callLayouts).nextblock

def load (use : h.ThenReadAt next other origin cell ref fn) :=
  (use.read.assign size extras).atInputs (fun i => (i,use.ids i))

omit [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store] in
theorem exactRead :
    ReadResult size extras (sz := dst.size) (sg := dst.signed) (use.load size extras) z := by
  rintro i le m tr last after ⟨quiet,same,eq,_⟩
  rw [Control.ofCType_size]
  exact ⟨quiet,same,(use.input i).range,eq⟩

def Limits (use : h.ThenReadAt next other origin cell ref fn) :=
  ∀ n s xs t, extras.Holds
    ((readArgs size extras _ (use.exactRead size extras) p).context ctx.store).store n s xs t →
    extras.Holds ctx.store n s xs t

variable (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (h.call.asRhsAt size extras dst (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits)

def beginAt (use : h.ThenReadAt next other origin cell ref fn)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (h.call.asRhsAt size extras dst (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits) :=
  (h.assignAt size extras (Together.firstId scope callee.toNat ref.toNat) use.ids tick one).withEntry
    (fun i _ ge e le m => use.linked.Links ge e ∧
      Ready next ((bindings i).inScope scope) (use.ids i) (other i) (origin i) le m)

theorem covered : (use.beginAt size extras tick one).Covered := by
  refine ⟨h.call.arg.domain,?_⟩
  intro i
  let g := globalenv (use.linked.linked callLayouts)
  let start := use.linked.initial callLayouts
  obtain ⟨m,world,agree⟩ := (contents_iff (Genv.to_senv g.genv_genv) start).mp (h.store.valid i)
  obtain ⟨le,ready,second⟩ := (h.store.defined.readyPair_iff use.defined i world).mpr (use.roots i)
  have links := use.linked.resolves callLayouts
  exact ⟨Main.noProviders,g,empty_env,le,m,⟨⟨links.1,ready.ints⟩,ready,agree⟩,links,second⟩

variable [Supports (frameHistory (bytes p)) extras ctx.store]

def finish (use : h.ThenReadAt next other origin cell ref fn)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (two : use.Limits size extras) :=
  IntegerCall.Prepared.assignReadIn size extras _ (use.exactRead size extras) bindings ref fn
    use.bodyReady use.resources.second use.accounted (tempId (scope.length+1)) tick two

def sequence (use : h.ThenReadAt next other origin cell ref fn)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (h.call.asRhsAt size extras dst (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits)
    (two : use.Limits size extras) (keeps : Certified.KeepsLimits extras ctx.store) :=
  Certified.sequence use.resources (use.beginAt size extras tick one) (use.finish size extras tick two)
    (use.covered size extras tick one)
    (by
      rintro i xi ge e le m entry _ _ _ ⟨_,_,_,_,_,⟨⟨_,_,_,kept,_⟩,_⟩,_,rfl,_,ready,agree,_⟩
      exact ⟨entry.2.1.2,⟨entry.2.2.preserved ready.world kept,agree⟩,ready.ints⟩)
    tick keeps

theorem bounds (two : use.Limits size extras) :
    sequenceCost standard oneStepCosts
      (withExtras (use.beginAt size extras tick one).bounds .nil)
      (withExtras (use.finish size extras tick two).bounds .nil) =
    Resource.costs ⟨fun _ => maxTests tree + path.testsBound + next.testsBound + 19⟩
      ⟨fun _ => max (bytes k) (bytes p)⟩ CResource.zero := by
  let tests := path.testsBound
  let more := next.testsBound
  change sequenceCost standard oneStepCosts
    (sequenceCost standard oneStepCosts
      (sequenceCost standard oneStepCosts (controlCosts tree)
        (invocationCost standard oneStepCosts (costsFor (parameterBytes [k])))) (testedCosts tests))
    (sequenceCost standard oneStepCosts (testedCosts more)
      (invocationCost standard oneStepCosts (costsFor (parameterBytes [p])))) = _
  rw [invokeBounds,invokeBounds]
  erw [released (maxTests tree + 1) 4 0 (bytes k),
    released _ (tests + 1) _ 0,released (more + 1) 4 0 (bytes p),released]
  simp only [Nat.zero_max,Nat.max_zero]
  rw [show maxTests tree + 1 + 4 + 2 + (tests+1) + 2 + (more+1+4+2) + 2 =
    maxTests tree + path.testsBound + next.testsBound + 19 by unfold tests more; omega]

/-- Both paths can branch or form one-past intermediates. The load
reaches a live interior element of the updated heap. The store and
the second call preserve all other known cells. -/
def deliver (use : h.ThenReadAt next other origin cell ref fn)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : (h.call.asRhsAt size extras dst (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (two : use.Limits size extras := by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let before := use.beginAt size extras tick one
    let program := use.sequence size extras tick one two keeps
    { code : statement //
      before.Covered ∧ CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
        (invoke ref (.deref addr) fn) none ∧ code = program.val ∧
      ∀ i xi ge f c e le m, before.entry i xi ge e le m →
        let start := state.State f code c e le m
        let stored := convertInt dst (y i)
        Total xi ge start fun xs last =>
          (∃ prepared changed after output, last = .State f .Sskip c e output after ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Store (use.ids i) prepared (out i) (element i) stored changed ∧
            Initialized (use.ids i) changed (out i) (element i) stored ∧
            Initialized (use.ids i) changed (other i) (cell i) (z i) ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block changed b) changed after ∧
            Initialized (use.ids i) after (out i) (element i) stored ∧
            Initialized (use.ids i) after (other i) (cell i) (z i) ∧
            Agrees (heap i) (h.updated i).contents (use.ids i) after ∧
            Ready path ((bindings i).inScope scope) (use.ids i) (out i) (first i) output after ∧
            Ready next ((bindings i).inScope scope) (use.ids i) (other i) (origin i) output after ∧
            HoldsInt output (tempId scope.length) q (result i)) ∧
          events xs = E0 ∧ Budget start xs last (maxTests tree + path.testsBound + next.testsBound + 19)
            (max (bytes k) (bytes p)) 0 ∧ extras.Holds ctx.store (size i) start xs last } := by
  intro before program
  refine ⟨program.val,program.property.2.1,use.resources,rfl,?_⟩
  intro i xi ge f c e le m entry start stored
  apply Total.weaken (program.property.2.2.2.2.2 i xi ge f c e le m entry)
  rintro xs last ⟨⟨output,after,done,t,u,mid,changed,tr,lhs,rfl,same,_,kept,held⟩,charged⟩
  obtain ⟨_,_,_,prepared,rfl,⟨⟨rfl,prior,_,preserved,_⟩,_⟩,rfl,rfl,store,ready,agree,_⟩ := lhs
  have second := entry.2.2.preserved ready.world preserved
  have known : (h.updated i).contents (out i).id (element i).val = some stored :=
    ite_eq_left ⟨rfl,rfl⟩
  have final : Agrees (heap i) (h.updated i).contents (use.ids i) after := agree.unchanged same
  have actual := (congrArg (fun charges =>
    (required extras).Holds (withExtras charges ctx.store) (size i) start xs last)
    (use.bounds size extras tick one two)).mp charged
  obtain ⟨time,space,extra⟩ := actual
  exact ⟨⟨_,_,_,_,done,prior,store,agree _ _ known,agree _ _ (use.known i),same,
    final _ _ known,final _ _ (use.known i),final,ready.unchanged same kept,second.unchanged same kept,held⟩,tr,⟨time,space.space,space.exit⟩,extra⟩

end ThenReadAt

end PreparedCallStore
end Pointer

namespace WriteThrough

/-- A write made by the callee separates two changes of frame.
Only the middle store can change bytes in the caller's objects. -/
structure Effect {h : CHeap scalarTarget} {d : ScalarDecl} {n : Int} (ids : Blocks)
    (ref : CDynamicMemoryBlock h ⟨d,n⟩) (cell : Fin n.toNat) (contents : Contents)
    (z : Int) (m after : mem) : Prop where
  store : ∃ entered changed,
    Mem.unchanged_on (fun b _ => Mem.valid_block m b) m entered ∧
    Store ids entered ref cell z changed ∧
    Mem.unchanged_on (fun b _ => Mem.valid_block m b) changed after
  world : Realizes h ids after
  agree : Agrees h (write contents ref cell z) ids after

theorem Effect.initialized {h : CHeap scalarTarget} {d : ScalarDecl} {n z : Int} {ids : Blocks}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {cell : Fin n.toNat} {contents : Contents} {m after : mem}
    (effect : Effect ids ref cell contents z m after) : Initialized ids after ref cell z :=
  effect.agree ref cell (ite_eq_left ⟨rfl,rfl⟩)

/-- A later frame can reserve and release fresh memory while preserving
the earlier store and every known value. -/
theorem Effect.preserved {h : CHeap scalarTarget} {d : ScalarDecl} {n z : Int} {ids : Blocks}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {cell : Fin n.toNat} {contents : Contents} {m mid after : mem}
    (effect : Effect ids ref cell contents z m mid)
    (kept : Mem.unchanged_on (fun b _ => Mem.valid_block mid b) mid after) :
    Effect ids ref cell contents z m after := by
  refine ⟨?_,effect.world.unchanged kept,Agrees.unchanged effect.agree kept⟩
  obtain ⟨entered,changed,entry,stored,exit⟩ := effect.store
  refine ⟨_,_,entry,stored,Mem.unchanged_on_trans _ _ _ _ exit ?_⟩
  apply Mem.unchanged_on_implies _ _ _ _ kept
  intro b _ old _
  exact Mem.valid_block_unchanged_on _ _ _ _ exit
    (Mem.store_valid_block_1 _ _ _ _ _ _ stored b
      (Mem.valid_block_unchanged_on _ _ _ _ entry old))

/-- Include bytes omitted from the source's partial description. Every
caller region disjoint from the selected storage is preserved. -/
theorem Effect.outside {h : CHeap scalarTarget} {d : ScalarDecl} {n z : Int} {ids : Blocks}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {cell : Fin n.toNat} {contents : Contents} {m after : mem}
    (effect : Effect ids ref cell contents z m after) (P : block → Z → Prop)
    (old : ∀ b i, P b i → Mem.valid_block m b)
    (apart : ∀ i, (offset d cell.val : Int) ≤ intOfZ i ∧
      intOfZ i < (offset d cell.val : Int) + stride d → ¬P (ids ref.id) i) :
    Mem.unchanged_on P m after := by
  obtain ⟨entered,changed,entry,stored,exit⟩ := effect.store
  apply Mem.unchanged_on_trans P m entered after
    (Mem.unchanged_on_implies _ _ _ _ entry (fun b i member _ => old b i member))
  apply Mem.unchanged_on_trans P entered changed after _
    (Mem.unchanged_on_implies _ _ _ _ exit (fun b i member _ => old b i member))
  apply Mem.store_unchanged_on _ _ _ _ _ _ _ stored
  intro byte within
  apply apart
  change intOfZ (zOfInt (offset d cell.val)) ≤ intOfZ byte ∧ intOfZ byte <
    intOfZ (ZArith.BinInt.Z.add (zOfInt (offset d cell.val)) (size_chunk (scalarChunk d.kind))) at within
  rw [Layout.plus,intOfZ_zOfInt,(layout_exact (PTree.empty _) d).2.2.1] at within
  exact within

private def signatureOf (d : ScalarDecl) : List (ident × Ctypes.type) :=
  [(tempId 0,ptrType d),(tempId 1,scalarExprType d)]

private def place (d : ScalarDecl) :=
  Pointer.loadCode d (localPlace (tempId 0) (ptrType d))

private def action (d : ScalarDecl) :=
  statement.Sassign (place d) (localPlace (tempId 1) (scalarExprType d))

private def implementation (d : ScalarDecl) :=
  functionBody (signatureOf d) (scalarExprType d) (.Ssequence (action d) (.Sreturn (some (place d))))

def bytes (d : ScalarDecl) := 8 + stride d

private theorem frameSize (g : genv) (d : ScalarDecl) :
    frameBytes g (signatureOf d) = bytes d := by
  simp only [signatureOf,frameBytes,List.map_cons,List.sum_cons,List.map_nil,List.sum_nil,Nat.add_zero]
  rw [(layout_exact g.genv_cenv d).1]
  rfl

private theorem cast {d : ScalarDecl} {z : Int} (range : scalarRange d.kind z) (m : mem) :
    Cop.sem_cast (scalarDatum d.kind z) (scalarExprType d) (scalarExprType d) m =
      some (scalarDatum d.kind z) := by
  have ok := scalar_cast d range m
  rw [scalar_unqualified] at ok
  exact ok

/-- Load the pointer from its local slot on both occasions. The first
load selects the destination. The second reads the updated heap. -/
private theorem calleeReturns {d : ScalarDecl} {h : CHeap scalarTarget} {n z : Int}
    {ids : Blocks} {m : mem} {contents : Contents} {extras : Rules ctx.rs}
    [Supports (storeFrameHistory (bytes d)) extras ctx.store]
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (ref : CDynamicMemoryBlock h ⟨d,n⟩) (cell : Fin n.toNat) (range : scalarRange d.kind z)
    (size : Nat) (xi : ExternalCalls) (g : genv) :
    Returns (required extras) (withExtras (storeFrameCosts (bytes d)) ctx.store) size xi g
      (.Internal (implementation d)) [ptrValue d (ids ref.id) cell.val,scalarDatum d.kind z] m
      (fun tr v after => tr = E0 ∧ v = scalarDatum d.kind z ∧ Effect ids ref cell contents z m after) := by
  let ptr := Binding.pointer (tempId 0) d (ids ref.id) (sizeWord (offset d cell.val))
  let arg := Binding.mk (tempId 1) d z range
  let ps := [ptr,arg]
  have distinct : (ps.map Binding.id).Nodup := by
    change [tempId 0,tempId 1].Nodup
    decide
  obtain ⟨e,allocated,entered,_,frame⟩ := frame_exists g m distinct
  have entry := frame.entry_preserves
  have active := world.unchanged entry
  obtain ⟨changed,stored,updated,known⟩ :=
    Agrees.initialize (Agrees.unchanged agree entry) active ref cell range
  have ptrIn : ptr ∈ ps := .head _
  have argIn : arg ∈ ps := .tail _ (.head _)
  have valid := world.valid ref.id ref.id_lt_next
  have reload : ExactValue g e (create_undef_temps []) changed (place d) (scalarDatum d.kind z) :=
    updated.read (known ref cell (ite_eq_left ⟨rfl,rfl⟩))
      (frame.read_after_store valid stored ptrIn _)
  refine frame.storeReturns (ctx := ctx) (extras := extras) (action := action d)
    (ty := scalarExprType d) (body := place d) (v := scalarDatum d.kind z) (out := scalarDatum d.kind z)
    (frameSize g d) stored ?_ ?_ ?_ size xi ?_
  · exact reload
  · exact cast range changed
  · intro final saved
    exact ⟨rfl,rfl,⟨_,_,entry,stored,saved⟩,updated.kept saved world.valid,
      Agrees.kept known saved (fun j lt _ => world.valid j lt)⟩
  · have dest : ExactValue g e (create_undef_temps []) entered
        (localPlace (tempId 0) (ptrType d)) (ptrValue d (ids ref.id) cell.val) :=
      frame.bound.read ptrIn _
    refine assign_step (Static.deref_exact (scalarExprType d) dest)
      (layout_exact g.genv_cenv d).2.2.2.1 (frame.bound.read argIn _) (cast range entered) ?_ xi
    rw [active.unsigned ref (Nat.le_of_lt cell.isLt)]
    exact stored


variable {d : ScalarDecl} {p : CVarRef (ScopedDraft scope) (CPointerType d.type)}
    {v : CVarRef (ScopedDraft scope) d.type} {fn : FunctionRef scope d}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩}
    {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents} {z : I → Int}

namespace Prepared

variable (h : Prepared ctx fn p v out cell contents z)

def definition (_ : Prepared ctx fn p v out cell contents z) : function := implementation d

def symbol (_ : Prepared ctx fn p v out cell contents z) : ident := tempId (scope.length + 2)

def image := functionImage h.definition h.symbol Pointer.callLayouts

def initial :=
  (Genv.init_mem (Static.image h.image)).get
    (Option.isSome_iff_exists.mpr (function_initialized h.definition h.symbol Pointer.callLayouts))

def blocks (_ : I) : Blocks := frameBlock h.initial.nextblock

def entry (ids : I → Blocks) : Entry I := fun i _ ge e le m =>
  Resolves ge e h.symbol (.Internal h.definition) [ptrType d,scalarExprType d] (scalarExprType d) ∧
  Realizes (heap i) (ids i) m ∧ Agrees (heap i) (contents i) (ids i) m ∧
  PTree.get (tempId p.toNat) le = some (ptrValue d (ids i (out i).id) (cell i).val) ∧
  PTree.get (tempId v.toNat) le = some (scalarDatum d.kind (z i))

def result (ids : I → Blocks) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  tr = E0 ∧ last = PTree.set (tempId scope.length) (scalarDatum d.kind (z i)) le ∧
  (PTree.get (tempId scope.length) last).bind (readBack d.kind) = some (z i) ∧
  Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧ Matches p (h.updated i) last after

private theorem fresh (r : CVarRef (ScopedDraft scope) (CPointerType d.type)) :
    tempId r.toNat ≠ tempId scope.length :=
  fun eq => Nat.ne_of_lt (List.getElem?_eq_some_iff.mp r.declared).1 (tempId_injective eq)

variable (extras : Rules ctx.rs) [Supports (storeFrameHistory (bytes d)) extras ctx.store]

/-- The context must also cover the full target history when it asks for
extra target observations. The source budget was already checked. -/
def Limits (ctx : ScopedDraft scope) (extras : Rules ctx.rs) :=
  ∀ n s xs t, extras.Holds (invocationCost extras ctx.store ctx.store) n s xs t →
    extras.Holds ctx.store n s xs t

def assign (ids : I → Blocks) (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :
    Certified ctx extras (call fn p v)
      (fun src code => src = call fn p v ∧ MapsSlot (symbols fn.toNat h.symbol) fn.toNat h.symbol ∧
        ctx.coversCall scope (site fn) (charges d) ∧
        type_of_fundef (.Internal h.definition) = .Tfunction [ptrType d,scalarExprType d]
          (scalarExprType d) CompCert4Lean.Common.AST.cc_default ∧
        code = callCode (some (tempId scope.length)) h.symbol [ptrType d,scalarExprType d]
          (scalarExprType d) [pointer p,.Etempvar (tempId v.toNat) (scalarExprType d)])
      size (h.entry ids) (h.result ids) := by
  refine ⟨h.resources,_,invocationCost standard oneStepCosts (storeFrameCosts (bytes d)),
    ⟨rfl,named _ _,h.accounted,rfl,rfl⟩,?_⟩
  rintro i xi g f k e le m ⟨linked,world,agree,ptr,arg⟩
  have args : ExactArgs g e le m [pointer p,.Etempvar (tempId v.toNat) (scalarExprType d)]
      [ptrType d,scalarExprType d] [ptrValue d (ids i (out i).id) (cell i).val,scalarDatum d.kind (z i)] :=
    .cons (temp_exact _ ptr) rfl (.cons (temp_exact _ arg) (cast (h.range i) m) .nil)
  have bodyRun := calleeReturns (ctx := ctx) (extras := extras) world agree
    (out i) (cell i) (h.range i) (size i) xi g
  have run : Executes (required extras)
      (withExtras (invocationCost standard oneStepCosts (storeFrameCosts (bytes d)))
        (invocationCost extras ctx.store ctx.store)) (size i) xi g f k e le m
      (callCode (some (tempId scope.length)) h.symbol [ptrType d,scalarExprType d]
        (scalarExprType d) [pointer p,.Etempvar (tempId v.toNat) (scalarExprType d)])
      (h.result ids i le m) := by
    rw [invocation_split]
    apply Executes.call (tick _) linked args bodyRun
    rintro _ _ _ ⟨rfl,rfl,effect⟩
    refine ⟨rfl,rfl,?_,effect,ids i,effect.world,effect.agree,?_⟩
    · simp only [set_opttemp]
      erw [PTree.gss,Option.bind_some]
      exact read_back (h.range i)
    · simp only [set_opttemp,PTree.gso _ le (fresh p),ptr,Input.address,updated,Int.toNat_natCast]
  apply Total.weaken run
  rintro xs t ⟨done,steps,space,more⟩
  exact ⟨done,steps,space,keeps _ _ _ _ more⟩

/-- Realize the caller inputs after linking. The same construction
works when additional functions precede the heap in memory. -/
theorem realize (i : I) (xi : ExternalCalls) (g : genv) (start : mem)
    (linked : Resolves g empty_env h.symbol (.Internal h.definition)
      [ptrType d,scalarExprType d] (scalarExprType d)) :
    ∃ le m, h.entry (fun _ => frameBlock start.nextblock) i xi g empty_env le m := by
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv g.genv_genv) start).mp (h.valid i)
  let addr := ptrValue d (frameBlock start.nextblock (out i).id) (cell i).val
  let le := PTree.set (tempId v.toNat) (scalarDatum d.kind (z i))
    (PTree.set (tempId p.toNat) addr (PTree.empty _))
  refine ⟨le,m,linked,world,agree,?_,PTree.gss _ _ _⟩
  exact (PTree.gso _ _ (fun eq => h.apart (tempId_injective eq))).trans (PTree.gss _ _ _)


/-- Link the actual callee, realize all source generations and install
both typed variables. There is no client-supplied Clight premise. -/
theorem covered (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :
    (h.assign extras h.blocks size tick keeps).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  exact ⟨Main.noProviders,globalenv h.image,empty_env,
    h.realize i _ _ h.initial (function_resolves (fn := h.definition) rfl Pointer.callLayouts (PTree.gempty _ _))⟩

variable [SupportsPure extras ctx.store]
    (both : CExpr.SequenceProof ctx (call fn p v) none (.deref (.var p)) none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Limits ctx extras)

private theorem nextFresh (r : CVarRef (ScopedDraft scope) (CPointerType d.type)) :
    tempId r.toNat ≠ tempId (scope.length+1) :=
  fun eq => Nat.ne_of_lt (Nat.lt_succ_of_lt (List.getElem?_eq_some_iff.mp r.declared).1)
    (tempId_injective eq)

def reload (h : Prepared ctx fn p v out cell contents z) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store]
    (both : CExpr.SequenceProof ctx (call fn p v) none (.deref (.var p)) none) :=
  (certifyHeapReadIn ctx extras p both.second (tempId (scope.length+1)) (nextFresh p)).atInputs h.updated

/-- Deliver both statements only after checking the combined source
obligation. The caller needs no initial value at the overwritten cell. -/
def storeReload (h : Prepared ctx fn p v out cell contents z) (extras : Rules ctx.rs)
    [Supports (storeFrameHistory (bytes d)) extras ctx.store] [SupportsPure extras ctx.store]
    (both : CExpr.SequenceProof ctx (call fn p v) none (.deref (.var p)) none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok)
    (limits : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence both
    (h.assign extras h.blocks (fun i => offset d (len i).toNat) tick keeps)
    (h.reload extras both) (h.covered extras _ tick keeps)
    (fun _ _ _ _ _ _ _ _ _ _ result => result.2.2.2.2) tick limits

theorem targetBounds (d : ScalarDecl) :
    sequenceCost standard oneStepCosts
      (invocationCost standard oneStepCosts (storeFrameCosts (bytes d))) oneStepCosts =
      Resource.costs ⟨fun _ => 10⟩ ⟨fun _ => bytes d⟩ CResource.zero := by
  erw [invocationReleased 5 (bytes d),released 7 1 (bytes d) 0,Nat.max_zero]

/-- In every matching caller state the callee result and the later
dereference denote the same scalar. Both registers remain available.
The second operation adds no frame bytes. -/
theorem run (i : I) (xi : ExternalCalls) (g : genv) (f : function) (k : cont) (e : env) (le : temp_env) (m : mem)
    (input : h.entry h.blocks i xi g e le m)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok)
    (limits : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let code := (h.storeReload extras both tick keeps limits).val
    let start := state.State f code k e le m
    Total xi g start fun xs last =>
      (∃ output after, last = .State f .Sskip k e output after ∧
        Effect (h.blocks i) (out i) (cell i) (contents i) (z i) m after ∧
        Matches p (h.updated i) output after ∧
        (PTree.get (tempId scope.length) output).bind (readBack d.kind) = some (z i) ∧
        (PTree.get (tempId (scope.length+1)) output).bind (readBack d.kind) = some (z i)) ∧
      events xs = E0 ∧ Budget start xs last 10 (bytes d) 0 ∧
      extras.Holds ctx.store (offset d (len i).toNat) start xs last := by
  intro code start
  have pair := (h.storeReload extras both tick keeps limits).property
  apply Total.weaken (pair.2.2.2.2.2 i xi g f k e le m input)
  rintro xs last ⟨⟨_,_,done,_,_,mid,_,tr,⟨rfl,_,read,effect,_⟩,rfl,rfl,matched,rfl,got⟩,charged⟩
  have actual := (congrArg (fun bound =>
    (required extras).Holds (withExtras bound ctx.store) (offset d (len i).toNat) start xs last)
    (targetBounds d)).mp charged
  obtain ⟨steps,space,more⟩ := actual
  refine ⟨⟨_,_,done,effect,matched,?_,got⟩,tr,⟨steps,space.space,space.exit⟩,more⟩
  have apart : tempId scope.length ≠ tempId (scope.length+1) :=
    fun eq => Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq)
  erw [PTree.gso _ mid apart]
  exact read

/-- Use the same two statements as ordered scalar operands. Their
temporaries are distinct so the reload cannot erase the return value. -/
def arguments (ids : I → Blocks)
    (both : CExpr.SequenceProof ctx (call fn p v) none (.deref (.var p)) none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :
    Arguments ctx extras (fun i => offset d (len i).toNat) (.cons d.type (.cons d.type .nil)) :=
  .cons (Argument.scalar (d := d) (ctx := ctx) (extras := extras) (extra := ctx.store)
    (tempId scope.length) (h.assign extras ids _ tick keeps) (by
      rintro i _ _ _ _ _ ⟨_,rfl,_⟩
      exact ⟨z i,h.range i,PTree.gss _ _ _⟩))
    (.cons (Argument.scalar (d := d) (ctx := ctx) (extras := extras) (extra := ctx.store)
      (tempId (scope.length+1)) (h.reload extras both) (by
        rintro i _ _ _ _ _ ⟨_,_,_,rfl,_⟩
        exact ⟨z i,h.range i,PTree.gss _ _ _⟩)) .nil)

theorem ready {ids : I → Blocks} {i xi g e le m} (start : h.entry ids i xi g e le m) :
    (h.arguments extras ids both tick keeps).Ready i xi g e le m := by
  refine ⟨start,?_⟩
  rintro _ _ _ _ ⟨⟨_,_,_,_,matched⟩,_⟩
  refine ⟨Argument.ready_one _ matched,?_⟩
  intro _ _ _ _ run
  obtain ⟨_,⟨⟨_,_,_,rfl,_⟩,_⟩,_⟩ := Argument.eval_one _ run
  exact PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq))

theorem ordered {ids : I → Blocks} {i le m tr last after vs}
    (run : (h.arguments extras ids both tick keeps).Eval i le m tr last after vs) :
    tr = E0 ∧ Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧
    Matches p (h.updated i) last after ∧
    vs = [scalarDatum d.kind (z i),scalarDatum d.kind (z i)] ∧
    last = PTree.set (tempId (scope.length+1)) (scalarDatum d.kind (z i))
      (PTree.set (tempId scope.length) (scalarDatum d.kind (z i)) le) := by
  obtain ⟨_,_,_,x,_,_,⟨⟨rfl,rfl,observed,effect,_⟩,rx,hx⟩,more,_,rfl,rfl⟩ := run
  obtain ⟨y,⟨⟨rfl,rfl,matched,rfl,observed'⟩,ry,hy⟩,rfl⟩ := Argument.eval_one _ more
  erw [hx,Option.bind_some,read_back rx] at observed
  erw [hy,Option.bind_some,read_back ry] at observed'
  refine ⟨rfl,effect,matched,?_,rfl⟩
  rw [Option.some.inj observed,Option.some.inj observed']
  rfl

theorem evaluated {ids : I → Blocks} {i le m tr last after vs}
    (run : (h.arguments extras ids both tick keeps).Eval i le m tr last after vs) :
    tr = E0 ∧ Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧
    Matches p (h.updated i) last after ∧
    vs = [scalarDatum d.kind (z i),scalarDatum d.kind (z i)] := by
  obtain ⟨quiet,effect,matched,values,_⟩ := h.ordered extras both tick keeps run
  exact ⟨quiet,effect,matched,values⟩

/-- A consumer of the two arguments receives both converted values and
the changed memory. No argument, frame or slot proof is left to it. -/
theorem executeArgs {ids : I → Blocks} {i xi g e le m f k}
    {base : RStore [StepCost,Storage]} {extra : RStore ctx.rs} {code : statement} {Q : Post}
    (start : h.entry ids i xi g e le m)
    (finish : ∀ last after, Effect (ids i) (out i) (cell i) (contents i) (z i) m after →
      Matches p (h.updated i) last after →
      ExactArgs g e last after (h.arguments extras ids both tick keeps).registers
        [scalarExprType d,scalarExprType d] [scalarDatum d.kind (z i),scalarDatum d.kind (z i)] →
      Executes (required extras) (withExtras base extra) (offset d (len i).toNat)
        xi g f k e last after code Q) :
    let args := h.arguments extras ids both tick keeps
    Executes (required extras) (withExtras (args.bounds base) (args.extra extra))
      (offset d (len i).toNat) xi g f k e le m (args.wrap code) Q := by
  intro args
  apply Arguments.execute (as := args) (tick _) (h.ready extras both tick keeps start)
  intro tr last after vs run
  obtain ⟨rfl,effect,matched,rfl⟩ := h.evaluated extras both tick keeps run
  exact finish last after effect matched (run.exact g e)

end Prepared

namespace Prepared.Applied
variable {J : Type w} {ret : ScalarDecl} {vs : J → ScalarDecl.Arguments [d,d]}
    {answers : J → ret.Value} {consumer : ScalarDecl.Body [d,d] ret vs answers}
    {ref : Consumer scope d ret} {input : I → J}
    {h : Prepared ctx fn p v out cell contents z}
    (use : h.Applied consumer ref input)

include use in
/-- Both arguments initialize their own position in the consumer frame.
The stored representations are valid for characters and floats too. -/
theorem values (i : I) :
    actuals (frameBindings id (vs (input i)) 0) =
      [scalarDatum d.kind (z i),scalarDatum d.kind (z i)] := by
  rw [use.actual]
  exact congr (congrArg List.cons (Binding.storage_datum (tempId 0) d (z i) (h.range i)))
    (congrArg (fun x => [x]) (Binding.storage_datum (tempId 1) d (z i) (h.range i)))

def target (use : h.Applied consumer ref input) :
    PreparedReturn id [d,d] vs ret answers consumer.term.expr :=
  .scalar consumer use.ready

def calleeId (_ : h.Applied consumer ref input) : ident := tempId (scope.length+3)
def resultId (_ : h.Applied consumer ref input) : ident := tempId (scope.length+4)

theorem separate : h.symbol ≠ use.calleeId := by
  intro eq
  exact Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq)

def slotMap := pairedSymbols fn.toNat ref.toNat h.symbol use.calleeId

theorem symbols :
    MapsSlot use.slotMap fn.toNat h.symbol ∧ MapsSlot use.slotMap ref.toNat use.calleeId :=
  paired ⟨fun eq => (use.distinct eq).elim,fun eq => (use.separate eq).elim⟩

def linked : program := pairImage h.symbol use.calleeId h.definition use.target.fn Pointer.callLayouts

theorem resolves :
    let g := globalenv use.linked
    Resolves g empty_env h.symbol (.Internal h.definition)
      [ptrType d,scalarExprType d] (scalarExprType d) ∧
    Resolves g empty_env use.calleeId (.Internal use.target.fn)
      [scalarExprType d,scalarExprType d] (scalarExprType ret) :=
  pair_resolves use.separate rfl use.target.signature Pointer.callLayouts

theorem initialized : ∃ m, Genv.init_mem (Static.image use.linked) = some m :=
  pair_initialized _ _ _ _ _

def initial := (Genv.init_mem (Static.image use.linked)).get (Option.isSome_iff_exists.mpr use.initialized)
def blocks (_ : I) : Blocks := frameBlock use.initial.nextblock

def entry (ids : I → Blocks) : Entry I := fun i xi ge e le m =>
  h.entry ids i xi ge e le m ∧ Resolves ge e use.calleeId (.Internal use.target.fn)
    [scalarExprType d,scalarExprType d] (scalarExprType ret)

theorem fromImage (i : I) (xi : ExternalCalls) :
    ∃ le m, use.entry use.blocks i xi (globalenv use.linked) empty_env le m := by
  obtain ⟨le,m,init⟩ := h.realize i xi _ use.initial use.resolves.1
  exact ⟨le,m,init,use.resolves.2⟩

variable (extras : Rules ctx.rs) [Supports (storeFrameHistory (bytes d)) extras ctx.store]
    [SupportsPure extras ctx.store]
    (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Prepared.Limits ctx extras)

def args (use : h.Applied consumer ref input) := h.arguments extras ids use.both tick keeps

theorem original : (use.args extras ids tick keeps).terms =
    parameterTerms id [d,d] (operands fn p v) := by
  funext j
  match j with
  | ⟨0,_⟩ => rfl
  | ⟨1,_⟩ => rfl

variable [Supports (frameHistory (Parameters.frameSize id [d,d])) extras ctx.store]

/-- The shared frame call consumes the saved registers. The source
expression and its argument types must match the delivered statement. -/
def assign (use : h.Applied consumer ref input) :=
  use.target.call (ctx := ctx) (fun i => offset d (len i).toNat) extras ref use.resources use.accounted
    (use.args extras ids tick keeps) (fun i j => input i = j) use.calleeId use.resultId
    use.symbols.2 (fun _ => tick _)
    (congrArg ((CFunc.withParameters consumer use.ready).invoke ref rfl)
      (use.original extras ids tick keeps)) rfl

theorem admitted {i xi ge e le m} (start : use.entry ids i xi ge e le m) :
    (use.assign extras ids tick keeps).entry i xi ge e le m := by
  refine ⟨start.2,h.ready extras use.both tick keeps start.1,?_⟩
  intro tr mid changed vals run
  exact ⟨_,rfl,(h.evaluated extras use.both tick keeps run).2.2.2.trans (use.values i).symm⟩

theorem covered : (use.assign extras use.blocks tick keeps).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨le,m,start⟩ := use.fromImage i Main.noProviders
  exact ⟨_,_,_,le,m,use.admitted extras _ tick keeps start⟩

theorem bounds : (use.assign extras ids tick keeps).bounds =
    Resource.costs ⟨fun _ => 16⟩ ⟨fun _ => bytes d⟩ CResource.zero := by
  have le : Parameters.frameSize id [d,d] ≤ bytes d := by
    change stride d + stride d ≤ 8 + stride d
    apply Nat.add_le_add_right
    cases d with
    | integer k => cases k with
      | character => decide
      | fixed k => cases k <;> decide
    | floating f => cases f <;> decide
  change sequenceCost standard oneStepCosts
    (invocationCost standard oneStepCosts (storeFrameCosts (bytes d)))
    (sequenceCost standard oneStepCosts oneStepCosts
      (invocationCost standard oneStepCosts (costsFor (Parameters.frameSize id [d,d])))) = _
  erw [invocationReleased 5 (bytes d),invocationReleased 2 (Parameters.frameSize id [d,d]),
    released 1 4 0 (Parameters.frameSize id [d,d]),Nat.zero_max,
    released 7 7 (bytes d) (Parameters.frameSize id [d,d]),Nat.max_eq_left le]

/-- The same extension law must cover both operands and the consumer. -/
def Limits (ctx : ScopedDraft scope) (extras : Rules ctx.rs) :=
  ∀ n s xs t, extras.Holds (sequenceCost extras ctx.store ctx.store
    (sequenceCost extras ctx.store ctx.store (invocationCost extras ctx.store ctx.store))) n s xs t →
    extras.Holds ctx.store n s xs t

/-- The write happens before the consumer enters its frame. On return
the source heap still describes memory, both operands are saved, and
the result has the consumer's own type and stored representation. -/
def Execution (use : h.Applied consumer ref input) (extras : Rules ctx.rs) (ids : I → Blocks)
    (i : I) (code : statement) (ge : genv) (e : env) (m : mem) (xi : ExternalCalls)
    (f : function) (k : cont) (le : temp_env) :=
    let start := state.State f code k e le m
    Total xi ge start fun xs last =>
      (∃ final mid after, last = .State f .Sskip k e final after ∧
        Effect (ids i) (out i) (cell i) (contents i) (z i) m mid ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block mid b) mid after ∧
        Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧
        Matches p (h.updated i) final after ∧
        (PTree.get use.resultId final).bind (readBack ret.kind) = some (ret.stored (answers (input i))) ∧
        PTree.get (tempId scope.length) final = some (scalarDatum d.kind (z i)) ∧
        PTree.get (tempId (scope.length+1)) final = some (scalarDatum d.kind (z i)) ∧
        ∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
      events xs = E0 ∧ Budget start xs last 16 (bytes d) 0 ∧
      extras.Holds ctx.store (offset d (len i).toNat) start xs last

theorem implements (fits : Limits ctx extras) {i xi ge f k e le m}
    (start : use.entry ids i xi ge e le m) :
    use.Execution extras ids i (use.assign extras ids tick keeps).code ge e m xi f k le := by
  let op := use.assign extras ids tick keeps
  apply Total.weaken (op.guarantees i xi ge f k e le m (use.admitted extras ids tick keeps start))
  rintro xs last ⟨⟨_,after,done,first,mid,changed,vals,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost,extra⟩
  obtain ⟨rfl,effect,matched,_,rfl⟩ := h.ordered extras use.both tick keeps ev
  have final := effect.preserved same
  unfold Certified.steps Certified.space at cost
  rw [show op.bounds = _ from use.bounds extras ids tick keeps] at cost
  refine ⟨⟨_,_,_,done,effect,same,final,?_,?_,?_,?_,?_⟩,tr,cost,fits _ _ _ _ extra⟩
  · obtain ⟨bs,world,agree,address⟩ := matched
    refine ⟨bs,world.unchanged same,agree.unchanged same,?_⟩
    exact (PTree.gso _ _ (fun eq => Nat.ne_of_lt
      (Nat.lt_of_lt_of_le (List.getElem?_eq_some_iff.mp p.declared).1 (Nat.le_add_right _ 4))
      (tempId_injective eq))).trans address
  · erw [PTree.gss,returned,Option.bind_some]
    exact read_back (ret.stored_range _)
  · erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_add_of_pos_right (by decide : 0 < 4))
      (tempId_injective eq)),PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq)),PTree.gss]
  · erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.add_lt_add_left (by decide : 1 < 4) _)
      (tempId_injective eq)),PTree.gss]
  · intro j lt
    erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ 4))
      (tempId_injective eq)),PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_succ_of_lt lt)
      (tempId_injective eq)),PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))]

/-- Instantiate the statement and both functions from the admitted
source. Every input has an entry in this image. The same code works
with any other compatible linking and choice of heap blocks. -/
def deliver (use : h.Applied consumer ref input) (extras : Rules ctx.rs)
    [Supports (storeFrameHistory (bytes d)) extras ctx.store] [SupportsPure extras ctx.store]
    [Supports (frameHistory (Parameters.frameSize id [d,d])) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Prepared.Limits ctx extras := by intro _ _ _ _ ok; exact ok)
    (fits : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :
    {code : statement // code = (use.assign extras use.blocks tick keeps).code ∧
      CExpr.ResourceProof ctx use.source ∧
      (∀ i xi, ∃ le m, use.entry use.blocks i xi (globalenv use.linked) empty_env le m) ∧
      ∀ ids i xi ge f k e le m, use.entry ids i xi ge e le m →
        use.Execution extras ids i code ge e m xi f k le} :=
  ⟨(use.covered extras tick keeps).deliver.val,rfl,use.resources,use.fromImage,
    fun ids _ _ _ _ _ _ _ _ start => use.implements extras ids tick keeps fits start⟩

end Prepared.Applied
end WriteThrough
end Heap
end LeanC.Native
