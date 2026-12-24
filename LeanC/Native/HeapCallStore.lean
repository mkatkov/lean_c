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

open LeanC.CExpr.ComputesScalar in
/-- The guard and displacement traversal may duplicate a pure continuation.
For an address save or a reload, every branch stays free of calls. -/
theorem Pointer.emit_no_calls {Γ : Type u} [CContext Γ] {d : ScalarDecl}
    {a : CExpr Γ (CPointerType d.type)} (path : Pointer d a)
    (use : expr → statement) (pure : ∀ x, directCalls (use x) = some []) :
    directCalls (path.emit use) = some [] := by
  induction path generalizing use with
  | var => exact pure _
  | add _ delta ih => exact ih _ fun _ => control_calls delta _ (fun _ => pure _)
  | tern test _ _ yes no =>
    exact control_calls test _ (calls_choose (yes use pure) (no use pure))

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

private def rhsSlot (i : Nat) (k : IntKind) := localPlace (tempId i) (intType k)

def Rhs.code : {d : ScalarDecl} → Rhs d → CompCert4Lean.Cfrontend.Clight.expr
  | d,.argument => localPlace (tempId 1) (scalarExprType d)
  | _,.integer t _ _ => lowerIntegerWith rhsSlot t.tree

private theorem Rhs.evaluated {d : ScalarDecl} (r : Rhs d) {z : Int} {g : genv}
    {e : env} {le : temp_env} {m : mem} (range : scalarRange d.kind z)
    (arg : ExactValue g e le m (localPlace (tempId 1) (scalarExprType d)) (scalarDatum d.kind z)) :
    typeof r.code = scalarExprType d ∧
    ExactValue g e le m r.code (scalarDatum d.kind (r.output z)) := by
  cases r with
  | argument => exact ⟨rfl,arg⟩
  | @integer k t f ev =>
    have typed (i k) : typeof (rhsSlot i k) = intType k := rfl
    refine ⟨?_,integer_exact_with (ev z range) typed ?_⟩
    · rw [code,lowerIntegerWith_type typed,IntegerTerm.tree_kind]
      rfl
    · intro i kind x ok
      unfold input at ok
      split at ok
      · rename_i pos
        subst i
        cases ok
        exact arg
      · contradiction

def Rhs.implementation {d : ScalarDecl} (r : Rhs d) :=
  storeAndReturn (signatureOf d) (scalarExprType d) (place d) r.code

def implementation (d : ScalarDecl) := (Rhs.argument (d := d)).implementation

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

private def notStore : state → Prop
  | .State _ (.Sassign ..) .. => False
  | _ => True

/-- Recover each assignment from consecutive Clight states, even if it
writes the same value. The lvalue and the actual successor memory
identify the write independently of the source evaluation. -/
inductive Stores (g : genv) (d : ScalarDecl) (b : block) : History → List Nat → Prop where
  | nil : Stores g d b [] []
  | skip {tr s xs js} (quiet : notStore s) (rest : Stores g d b xs js) :
      Stores g d b ((tr,s)::xs) js
  | write {tr f lhs rhs k e le m edge next xs j js off value}
      (atCell : ExactLocation g e le m lhs b off .Full)
      (address : Ptrofs.unsigned off = zOfInt (offset d j))
      (stored : Mem.store (scalarChunk d.kind) m b (zOfInt (offset d j)) value =
        some (memoryOf next))
      (rest : Stores g d b ((edge,next)::xs) js) :
      Stores g d b ((tr,.State f (.Sassign lhs rhs) k e le m)::(edge,next)::xs) (j::js)

theorem Stores.append {g d b xs ys is js}
    (first : Stores g d b xs is) (second : Stores g d b ys js) :
    Stores g d b (xs ++ ys) (is ++ js) := by
  induction first with
  | nil => exact second
  | skip quiet _ ih => exact .skip quiet ih
  | write loc off store _ ih => exact .write loc off store ih

theorem Stores.unique {g d b xs is js}
    (one : Stores g d b xs is) (two : Stores g d b xs js) : is = js := by
  induction one generalizing js with
  | nil => cases two; rfl
  | skip quiet _ ih =>
    cases two with
    | skip _ rest => exact ih rest
    | write => exact False.elim quiet
  | write loc off _ _ ih =>
    cases two with
    | skip quiet => exact False.elim quiet
    | write loc' off' _ rest =>
      obtain ⟨_,rfl,_⟩ := (loc _ _ _).mp ((loc' _ _ _).mpr ⟨rfl,rfl,rfl⟩)
      have eq := congrArg intOfZ (off.symm.trans off')
      rw [intOfZ_zOfInt,intOfZ_zOfInt] at eq
      exact congr (congrArg List.cons (Nat.eq_of_mul_eq_mul_right (stride_pos d)
        (Int.ofNat_inj.mp eq))) (ih rest)

/-- Load the pointer from its local slot on both occasions. The first
load selects the destination. The second reads the updated heap. -/
private theorem calleeReturns {d : ScalarDecl} (r : Rhs d) {h : CHeap scalarTarget} {n z : Int}
    {ids : Blocks} {m : mem} {contents : Contents} {extras : Rules ctx.rs}
    [Supports (storeFrameHistory (bytes d)) extras ctx.store]
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (ref : CDynamicMemoryBlock h ⟨d,n⟩) (cell : Fin n.toNat) (range : scalarRange d.kind z)
    (size : Nat) (xi : ExternalCalls) (g : genv) :
    ReturnsRecorded (required extras) (withExtras (storeFrameCosts (bytes d)) ctx.store) size xi g
      (.Internal r.implementation) [ptrValue d (ids ref.id) cell.val,scalarDatum d.kind z] m
      (fun xs v after => events xs = E0 ∧ v = scalarDatum d.kind (r.output z) ∧
        Effect ids ref cell contents (r.output z) m after ∧ Stores g d (ids ref.id) xs [cell.val]) := by
  let ptr := Binding.pointer (tempId 0) d (ids ref.id) (sizeWord (offset d cell.val))
  let arg := Binding.mk (tempId 1) d z range
  let ps := [ptr,arg]
  have distinct : (ps.map Binding.id).Nodup := by
    change [tempId 0,tempId 1].Nodup
    decide
  obtain ⟨e,allocated,entered,_,frame⟩ := frame_exists g m distinct
  have entry := frame.entry_preserves
  have active := world.unchanged entry
  have fits := r.range range
  obtain ⟨changed,stored,updated,known⟩ :=
    Agrees.initialize (Agrees.unchanged agree entry) active ref cell fits
  have ptrIn : ptr ∈ ps := .head _
  have argIn : arg ∈ ps := .tail _ (.head _)
  have valid := world.valid ref.id ref.id_lt_next
  have reload : ExactValue g e (create_undef_temps []) changed (place d) (scalarDatum d.kind (r.output z)) :=
    updated.read (known ref cell (ite_eq_left ⟨rfl,rfl⟩))
      (frame.read_after_store valid stored ptrIn _)
  have dest : ExactValue g e (create_undef_temps []) entered
      (localPlace (tempId 0) (ptrType d)) (ptrValue d (ids ref.id) cell.val) :=
    frame.bound.read ptrIn _
  obtain ⟨ty,evaluated⟩ := r.evaluated range (frame.bound.read argIn (create_undef_temps []))
  refine frame.storeReturnsRecorded (ctx := ctx) (extras := extras) (action := .Sassign (place d) r.code)
    (ty := scalarExprType d) (body := place d) (v := scalarDatum d.kind (r.output z)) (out := scalarDatum d.kind (r.output z))
    (frameSize g d) stored ?_ ?_ ?_ size xi ?_
  · exact reload
  · exact cast fits changed
  · intro k final saved
    refine ⟨rfl,rfl,⟨⟨_,_,entry,stored,saved⟩,updated.kept saved world.valid,
      Agrees.kept known saved (fun j lt _ => world.valid j lt)⟩,?_⟩
    exact .skip trivial (.write (Static.deref_exact (scalarExprType d) dest)
      (active.unsigned ref (Nat.le_of_lt cell.isLt)) stored
      (.skip trivial (.skip trivial (.skip trivial .nil))))
  · refine assign_step (x := scalarDatum d.kind (r.output z)) (Static.deref_exact (scalarExprType d) dest)
      (layout_exact g.genv_cenv d).2.2.2.1 evaluated ?_ ?_ xi
    · rw [ty]; exact cast fits entered
    rw [active.unsigned ref (Nat.le_of_lt cell.isLt)]
    exact stored


/-- The same scalar writer implementation is used by the registry and
the existing checked expression rule. The trace records the actual store. -/
def Rhs.Implements {d : ScalarDecl} (r : Rhs d) (fn : function) :=
  ∀ {h : CHeap scalarTarget} {n z : Int} {ids : Blocks} {m : mem} {contents : Contents},
    Realizes h ids m → Agrees h contents ids m →
    ∀ (ref : CDynamicMemoryBlock h ⟨d,n⟩) (cell : Fin n.toNat), scalarRange d.kind z →
    ∀ size xi g, ReturnsRecorded standard (storeFrameCosts (bytes d)) size xi g
      (.Internal fn) [ptrValue d (ids ref.id) cell.val,scalarDatum d.kind z] m
      (fun xs v after => events xs = E0 ∧ v = scalarDatum d.kind (r.output z) ∧
        Effect ids ref cell contents (r.output z) m after ∧ Stores g d (ids ref.id) xs [cell.val])

theorem Rhs.lowering {d : ScalarDecl} (r : Rhs d) : r.Implements r.implementation := by
  intro h n z ids m contents world agree ref cell range size xi g
  exact calleeReturns r (ctx := emptyDraft) (extras := .nil) world agree ref cell range size xi g

abbrev Implements (d : ScalarDecl) := (Rhs.argument (d := d)).Implements

theorem lowering (d : ScalarDecl) : Implements d (implementation d) :=
  Rhs.lowering .argument

variable {d : ScalarDecl} {fn : FunctionRef scope d} {ins : Actuals scope d I}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩}
    {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents} {z : I → Int}

private def writerId (scope : List Type) : ident := tempId (scope.length + 2)

private def writerCall (d : ScalarDecl) (id dst : ident) (args : List expr) :=
  callCode (some dst) id [ptrType d,scalarExprType d] (scalarExprType d) args

/-- Local, computed and effectful arguments all reach this same
dispatch after establishing the values of the two actual parameters. -/
private theorem writerDispatch {extras : Rules ctx.rs}
    [Supports (storeFrameHistory (bytes d)) extras ctx.store]
    {h : CHeap scalarTarget} {length' : Int} {addr : CDynamicMemoryBlock h ⟨d,length'⟩}
    {ids : Blocks} {g e le m size xi f c} {id dst : ident} {args : List expr}
    {cell : Fin length'.toNat} {z : Int} {before : Contents} {P : Post}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    (linked : Resolves g e id (.Internal (implementation d)) [ptrType d,scalarExprType d] (scalarExprType d))
    (actual : ExactArgs g e le m args [ptrType d,scalarExprType d]
      [ptrValue d (ids addr.id) cell.val,scalarDatum d.kind z])
    (range : scalarRange d.kind z) (world : Realizes h ids m)
    (agree : Agrees h before ids m)
    (done : ∀ after, Effect ids addr cell before z m after →
      P E0 (PTree.set dst (scalarDatum d.kind z) le) after) :
    ExecutesRecorded (required extras)
      (withExtras (invocationCost standard oneStepCosts (storeFrameCosts (bytes d)))
        (invocationCost extras ctx.store ctx.store)) size xi g f c e le m (writerCall d id dst args)
      (fun xs l t => P (events xs) l t ∧ Stores g d (ids addr.id) xs [cell.val]) := by
  rw [invocation_split]
  apply ExecutesRecorded.call tick linked actual
    (calleeReturns .argument (ctx := ctx) (extras := extras) world agree addr cell range size xi g)
  rintro xs _ _ ⟨silent,rfl,effect,log⟩
  refine ⟨?_,.skip trivial (log.append (.skip trivial .nil))⟩
  rw [events,events_append,silent]
  exact done _ effect

namespace Actuals

/-- A computed address is saved before dispatch. In particular a branch
selecting the address never copies the call into both arms. -/
def addressId (scope : List Type) := tempId (scope.length + 5)

def registers : Actuals scope d I → List expr
  | .locals p v => [pointer p,.Etempvar (tempId v.toNat) (scalarExprType d)]
  | .computed _ _ rhs => [.Etempvar (addressId scope) (ptrType d),lowerScalarExpr rhs.term]

def wrap (ins : Actuals scope d I) (body : statement) : statement :=
  match ins with
  | .locals .. => body
  | .computed path .. => .Ssequence (path.addressCode (addressId scope)) body

def saved (ins : Actuals scope d I) (addr : val) (le : temp_env) :=
  match ins with
  | .locals .. => le
  | .computed .. => PTree.set (addressId scope) addr le

theorem saved_slot (ins : Actuals scope d I) (addr : val) (le : temp_env) (j : Nat) (lt : j < scope.length) :
    PTree.get (tempId j) (ins.saved addr le) = PTree.get (tempId j) le := by
  cases ins with
  | locals => rfl
  | computed => exact PTree.gso _ _ (fun eq =>
      Nat.ne_of_lt (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ 5)) (tempId_injective eq))

def supplied (ins : Actuals scope d I) (le : temp_env) (z : Int) : Prop :=
  match ins with
  | .locals _ v => PTree.get (tempId v.toNat) le = some (scalarDatum d.kind z)
  | .computed .. => True

def setupSteps : Actuals scope d I → Nat
  | .locals .. => 0
  | .computed path .. => path.testsBound + 3

def before (ins : Actuals scope d I) {rs : List Type} (rules : Rules rs)
    (tick test body : RStore rs) : RStore rs :=
  match ins with
  | .locals .. => body
  | .computed .. => sequenceCost rules tick test body

/-- A direct call has no separate address statement. It needs no extra
target law for observing that statement. -/
def Selection (ins : Actuals scope d I) (ctx : ScopedDraft scope) (extras : Rules ctx.rs) : Prop :=
  match ins with
  | .locals .. => True
  | .computed .. => SupportsPure extras ctx.store

theorem selection (ins : Actuals scope d I) (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] : ins.Selection ctx extras := by
  cases ins with
  | locals => trivial
  | computed => exact (inferInstance : SupportsPure extras ctx.store)

end Actuals

namespace Prepared

variable (h : Prepared ctx fn ins out cell contents z)

def definition (_ : Prepared ctx fn ins out cell contents z) : function := implementation d

def symbol (_ : Prepared ctx fn ins out cell contents z) : ident := writerId scope

def image := functionImage h.definition h.symbol Pointer.callLayouts

def initial :=
  (Genv.init_mem (Static.image h.image)).get
    (Option.isSome_iff_exists.mpr (function_initialized h.definition h.symbol Pointer.callLayouts))

def blocks (_ : I) : Blocks := frameBlock h.initial.nextblock

def entry (ids : I → Blocks) : Entry I := fun i _ ge e le m =>
  Resolves ge e h.symbol (.Internal h.definition) [ptrType d,scalarExprType d] (scalarExprType d) ∧
  ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) le m ∧
  Agrees (heap i) (contents i) (ids i) m ∧ ins.supplied le (z i)

/-- Only the two operand positions are available. The address scratch
slot and the caller's bindings are outside this range. -/
def resultAt (_ : Prepared ctx fn ins out cell contents z) (slot : Fin 2) (ids : I → Blocks) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  tr = E0 ∧ last = PTree.set (tempId (scope.length + slot.val)) (scalarDatum d.kind (z i))
    (ins.saved (ptrValue d (ids i (out i).id) (cell i).val) le) ∧
  (PTree.get (tempId (scope.length + slot.val)) last).bind (readBack d.kind) = some (z i) ∧
  Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧
  ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) last after

variable (extras : Rules ctx.rs) [Supports (storeFrameHistory (bytes d)) extras ctx.store]

def Limits (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (ins : Actuals scope d I) :=
  ∀ n s xs t, extras.Holds (ins.before extras ctx.store ctx.store
      (invocationCost extras ctx.store ctx.store)) n s xs t →
    extras.Holds ctx.store n s xs t

def codeAt (slot : Fin 2) :=
  ins.wrap (writerCall d h.symbol (tempId (scope.length + slot.val)) ins.registers)

open LeanC.CExpr.ComputesScalar in
omit [Supports (storeFrameHistory (bytes d)) extras ctx.store] in
theorem single_call_at (slot : Fin 2) : directCalls (h.codeAt slot) = some [h.symbol] := by
  cases ins with
  | locals => rfl
  | computed path first rhs =>
    exact calls_seq (path.emit_no_calls (.Sset (Actuals.addressId scope)) (fun _ => rfl))
      (rfl : directCalls (callCode (some (tempId (scope.length + slot.val))) h.symbol [ptrType d,scalarExprType d]
        (scalarExprType d) (Actuals.computed path first rhs).registers) = some [h.symbol])

def base (ins : Actuals scope d I) :=
  ins.before standard oneStepCosts (testedCosts ins.path.testsBound)
    (invocationCost standard oneStepCosts (storeFrameCosts (bytes d)))

theorem base_cost (ins : Actuals scope d I) :
    base ins = Resource.costs ⟨fun _ => ins.setupSteps + 7⟩ ⟨fun _ => bytes d⟩ CResource.zero := by
  cases ins with
  | locals => exact invocationReleased 5 (bytes d)
  | computed path first rhs =>
    unfold base
    simp only [Actuals.before,Actuals.setupSteps,Actuals.path]
    erw [invocationReleased 5 (bytes d),released (path.testsBound + 1) 7 0 (bytes d),Nat.zero_max]

/-- Common call proof once the original inputs have supplied the exact
pointer and scalar. Frame release preserves all selected root bindings. -/
private theorem dispatch (slot : Fin 2) (ids : I → Blocks) (i : I) (size : Nat)
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    {xi g f k e le m}
    (linked : Resolves g e h.symbol (.Internal h.definition) [ptrType d,scalarExprType d] (scalarExprType d))
    (agree : Agrees (heap i) (contents i) (ids i) m)
    (ready : ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i)
      (ins.saved (ptrValue d (ids i (out i).id) (cell i).val) le) m)
    (args : ExactArgs g e (ins.saved (ptrValue d (ids i (out i).id) (cell i).val) le) m ins.registers
      [ptrType d,scalarExprType d] [ptrValue d (ids i (out i).id) (cell i).val,scalarDatum d.kind (z i)]) :
    Executes (required extras)
      (withExtras (invocationCost standard oneStepCosts (storeFrameCosts (bytes d)))
        (invocationCost extras ctx.store ctx.store)) size xi g f k e
      (ins.saved (ptrValue d (ids i (out i).id) (cell i).val) le) m
      (callCode (some (tempId (scope.length + slot.val))) h.symbol [ptrType d,scalarExprType d]
        (scalarExprType d) ins.registers) (h.resultAt slot ids i le m) := by
  apply Total.weaken (writerDispatch (ctx := ctx) (addr := out i) (cell := cell i) (z := z i)
    (P := h.resultAt slot ids i le m) tick linked args (h.range i) ready.world agree ?_)
  · rintro _ _ ⟨⟨_,_,eq,result,_⟩,cost⟩
    exact ⟨⟨_,_,eq,result⟩,cost⟩
  intro _ effect
  refine ⟨rfl,rfl,?_,effect,?_⟩
  · erw [PTree.gss,Option.bind_some]
    exact read_back (h.range i)
  · exact (Pointer.Ready.mk effect.world ready.ints ready.base).keep
      (Pointer.freshAt ins.path (ins.env i) _ (Nat.le_add_right _ _)) _

def assignAt (slot : Fin 2) (ids : I → Blocks) (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras ins := by intro _ _ _ _ ok; exact ok)
    (select : ins.Selection ctx extras := by first | exact trivial | apply Actuals.selection) :
    Certified ctx extras (ins.invoke fn)
      (fun src code => src = ins.invoke fn ∧ MapsSlot (symbols fn.toNat h.symbol) fn.toNat h.symbol ∧
        ctx.coversCall scope (site fn) (charges d) ∧
        type_of_fundef (.Internal h.definition) = .Tfunction [ptrType d,scalarExprType d]
          (scalarExprType d) CompCert4Lean.Common.AST.cc_default ∧ code = h.codeAt slot)
      size (h.entry ids) (h.resultAt slot ids) := by
  refine ⟨h.resources,h.codeAt slot,base ins,⟨rfl,named _ _,h.accounted,rfl,rfl⟩,?_⟩
  rintro i xi g f k e le m ⟨linked,ready,agree,supplied⟩
  have run : Executes (required extras)
      (withExtras (base ins) (ins.before extras ctx.store ctx.store
        (invocationCost extras ctx.store ctx.store))) (size i) xi g f k e le m
      (h.codeAt slot) (h.resultAt slot ids i le m) := by
    cases ins with
    | locals p v =>
      exact h.dispatch extras slot ids i _ (tick _) linked agree ready
        (.cons (temp_exact _ ready.base) rfl (.cons (temp_exact _ supplied) (cast (h.range i) m) .nil))
    | @computed ptr env val path first rhs =>
      letI : SupportsPure extras ctx.store := select
      have ev := (h.defined.run i).choose_spec.inScope
      have steps := (Pointer.form ev ready (Actuals.addressId scope) xi g f
        (.Kseq (callCode (some (tempId (scope.length + slot.val))) h.symbol [ptrType d,scalarExprType d]
          (scalarExprType d) (Actuals.computed path first rhs).registers) k) e).2
      let addr := ptrValue d (ids i (out i).id) (cell i).val
      have fresh := Pointer.freshAt path (env i) _ (Nat.le_add_right _ 5)
      have saved := ready.keep fresh addr
      have arg := scalar_expr_lowering rhs.inScope
      obtain ⟨_,rep,eval⟩ := (arg.evaluate i).result
      have actual := (scalar_stored rep).trans (congrArg (scalarDatum d.kind) (h.actuals.2 i).symm)
      rw [actual] at eval
      have convert : Cop.sem_cast (scalarDatum d.kind (z i)) (typeof (lowerScalarExpr rhs.term))
          (scalarExprType d) m = some (scalarDatum d.kind (z i)) := by
        rw [show typeof (lowerScalarExpr rhs.term) = _ from arg.type_correct]
        exact cast (h.range i) m
      have invoked := h.dispatch extras slot ids i (size i) (tick _) (xi := xi) (f := f) (k := k)
        (le := le) linked agree saved
        (.cons (temp_exact _ (PTree.gss _ _ _)) rfl (.cons (eval saved.ints g e m) convert .nil))
      unfold base codeAt
      simp only [Actuals.before,Actuals.wrap,sequence_split]
      apply Executes.seq (tick _) (testedValue (ctx := ctx) (extras := extras)
        (post := fun tr next mem => tr = E0 ∧ next = PTree.set (Actuals.addressId scope) addr le ∧ mem = m)
        steps ev.bounds.2.2 ⟨rfl,rfl,rfl⟩ _)
      rintro _ _ _ ⟨rfl,rfl,rfl⟩
      exact invoked
  apply Total.weaken run
  rintro xs t ⟨done,steps,space,more⟩
  exact ⟨done,steps,space,keeps _ _ _ _ more⟩

def result := h.resultAt 0
def code := h.codeAt 0

open LeanC.CExpr.ComputesScalar in
omit [Supports (storeFrameHistory (bytes d)) extras ctx.store] in
theorem single_call : directCalls h.code = some [h.symbol] := h.single_call_at 0

def assign (ids : I → Blocks) (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras ins := by intro _ _ _ _ ok; exact ok)
    (select : ins.Selection ctx extras := by first | exact trivial | apply Actuals.selection) :=
  h.assignAt extras 0 ids size tick keeps select

/-- Realize the caller inputs after linking. The same construction
works when additional functions precede the heap in memory. -/
theorem realize (i : I) (xi : ExternalCalls) (g : genv) (start : mem)
    (linked : Resolves g empty_env h.symbol (.Internal h.definition)
      [ptrType d,scalarExprType d] (scalarExprType d)) :
    ∃ le m, h.entry (fun _ => frameBlock start.nextblock) i xi g empty_env le m := by
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv g.genv_genv) start).mp (h.valid i)
  cases ins with
  | computed =>
    obtain ⟨le,ready⟩ := h.defined.ready i world
    exact ⟨le,m,linked,ready,agree,trivial⟩
  | locals p v =>
    let addr := ptrValue d (frameBlock start.nextblock (out i).id) (cell i).val
    let le := PTree.set (tempId v.toNat) (scalarDatum d.kind (z i))
      (PTree.set (tempId p.toNat) addr (PTree.empty _))
    refine ⟨le,m,linked,⟨world,?_,?_⟩,agree,PTree.gss _ _ _⟩
    · intro j t x found
      cases (IntegerBindings.inScope_slot found).2
    · exact (PTree.gso _ _ (fun eq => h.apart (tempId_injective eq))).trans (PTree.gss _ _ _)

/-- Link the actual callee, realize all source generations and install
the selected root and value inputs. There is no client-supplied Clight premise. -/
theorem covered (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras ins := by intro _ _ _ _ ok; exact ok)
    (select : ins.Selection ctx extras := by first | exact trivial | apply Actuals.selection) :
    (h.assign extras h.blocks size tick keeps select).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  exact ⟨Main.noProviders,globalenv h.image,empty_env,
    h.realize i _ _ h.initial (function_resolves (fn := h.definition) rfl Pointer.callLayouts (PTree.gempty _ _))⟩

variable [SupportsPure extras ctx.store]
    (both : CExpr.SequenceProof ctx (ins.invoke fn) none (.deref ins.address) none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Limits ctx extras ins)

def reload (h : Prepared ctx fn ins out cell contents z) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (ids : I → Blocks)
    (both : CExpr.SequenceProof ctx (ins.invoke fn) none (.deref ins.address) none) :=
  ((h.readAfter both).assignAt (fun i => offset d (len i).toNat) extras
    (scope.length+1) (Nat.le_succ _)).atInputs (fun i => (i,ids i))

/-- Deliver both statements only after checking the combined source
obligation. The caller needs no initial value at the overwritten cell. -/
def storeReload (h : Prepared ctx fn ins out cell contents z) (extras : Rules ctx.rs)
    [Supports (storeFrameHistory (bytes d)) extras ctx.store] [SupportsPure extras ctx.store]
    (both : CExpr.SequenceProof ctx (ins.invoke fn) none (.deref ins.address) none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras ins := by intro _ _ _ _ ok; exact ok)
    (limits : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence both
    (h.assign extras h.blocks (fun i => offset d (len i).toNat) tick keeps)
    (h.reload extras h.blocks both) (h.covered extras _ tick keeps)
    (fun _ _ _ _ _ _ _ _ _ _ result => ⟨result.2.2.2.2,result.2.2.2.1.agree⟩) tick limits

theorem targetBounds (ins : Actuals scope d I) :
    sequenceCost standard oneStepCosts (withExtras (base ins) .nil) (testedCosts ins.path.testsBound) =
      Resource.costs ⟨fun _ => ins.setupSteps + ins.path.testsBound + 10⟩ ⟨fun _ => bytes d⟩ CResource.zero := by
  erw [base_cost,released (ins.setupSteps + 7) (ins.path.testsBound + 1) (bytes d) 0,Nat.max_zero]
  rw [show ins.setupSteps + 7 + (ins.path.testsBound + 1) + 2 =
    ins.setupSteps + ins.path.testsBound + 10 by omega]

/-- In every matching caller state the callee result and the later
dereference denote the same scalar. Both registers remain available.
The second operation adds no frame bytes. -/
theorem run (i : I) (xi : ExternalCalls) (g : genv) (f : function) (k : cont) (e : env) (le : temp_env) (m : mem)
    (input : h.entry h.blocks i xi g e le m)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras ins := by intro _ _ _ _ ok; exact ok)
    (limits : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let code := (h.storeReload extras both tick keeps limits).val
    let start := state.State f code k e le m
    Total xi g start fun xs last =>
      (∃ output after, last = .State f .Sskip k e output after ∧
        Effect (h.blocks i) (out i) (cell i) (contents i) (z i) m after ∧
        ins.path.Ready ((ins.env i).inScope scope) (h.blocks i) (out i) (ins.start cell i) output after ∧
        (PTree.get (tempId scope.length) output).bind (readBack d.kind) = some (z i) ∧
        (PTree.get (tempId (scope.length+1)) output).bind (readBack d.kind) = some (z i)) ∧
      events xs = E0 ∧ Budget start xs last (ins.setupSteps + ins.path.testsBound + 10) (bytes d) 0 ∧
      extras.Holds ctx.store (offset d (len i).toNat) start xs last := by
  intro code start
  have pair := (h.storeReload extras both tick keeps limits).property
  apply Total.weaken (pair.2.2.2.2.2 i xi g f k e le m input)
  rintro xs last ⟨⟨_,_,done,_,_,mid,_,tr,⟨rfl,_,read,effect,_⟩,rfl,rfl,rfl,got,matched,_⟩,charged⟩
  have actual := (congrArg (fun bound =>
    (required extras).Holds (withExtras bound ctx.store) (offset d (len i).toNat) start xs last)
    (targetBounds ins)).mp charged
  obtain ⟨steps,space,more⟩ := actual
  refine ⟨⟨_,_,done,effect,matched,?_,got⟩,tr,⟨steps,space.space,space.exit⟩,more⟩
  have apart : tempId scope.length ≠ tempId (scope.length+1) :=
    fun eq => Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq)
  erw [PTree.gso _ mid apart]
  exact read

/-- Use the certified assignment itself as a scalar argument. -/
def argumentAt (slot : Fin 2) (ids : I → Blocks) (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Limits ctx extras ins) : Argument ctx extras size d :=
  Argument.scalar (d := d) (ctx := ctx) (extras := extras) (extra := ctx.store)
    (tempId (scope.length + slot.val)) (h.assignAt extras slot ids size tick keeps) (by
      rintro i _ _ _ _ _ ⟨_,rfl,_⟩
      exact ⟨z i,h.range i,PTree.gss _ _ _⟩)

/-- Use the same two statements as ordered scalar operands. Their
temporaries are distinct so the reload cannot erase the return value. -/
def arguments (ids : I → Blocks)
    (both : CExpr.SequenceProof ctx (ins.invoke fn) none (.deref ins.address) none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras ins := by intro _ _ _ _ ok; exact ok) :
    Arguments ctx extras (fun i => offset d (len i).toNat) (.cons d.type (.cons d.type .nil)) :=
  .cons (h.argumentAt extras 0 ids _ tick keeps)
    (.cons (Argument.scalar (d := d) (ctx := ctx) (extras := extras) (extra := ctx.store)
      (tempId (scope.length+1)) (h.reload extras ids both) (by
        rintro i _ _ _ _ _ ⟨_,_,rfl,_⟩
        exact ⟨z i,h.range i,PTree.gss _ _ _⟩)) .nil)

theorem ready {ids : I → Blocks} {i xi g e le m} (start : h.entry ids i xi g e le m) :
    (h.arguments extras ids both tick keeps).Ready i xi g e le m := by
  refine ⟨start,?_⟩
  rintro _ _ _ _ ⟨⟨_,_,_,effect,matched⟩,_⟩
  refine ⟨Argument.ready_one _ ⟨matched,effect.agree⟩,?_⟩
  intro _ _ _ _ run
  obtain ⟨_,⟨⟨_,_,rfl,_⟩,_⟩,_⟩ := Argument.eval_one _ run
  exact PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq))

theorem ordered {ids : I → Blocks} {i le m tr last after vs}
    (run : (h.arguments extras ids both tick keeps).Eval i le m tr last after vs) :
    tr = E0 ∧ Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧
    ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) last after ∧
    vs = [scalarDatum d.kind (z i),scalarDatum d.kind (z i)] ∧
    last = PTree.set (tempId (scope.length+1)) (scalarDatum d.kind (z i))
      (PTree.set (tempId scope.length) (scalarDatum d.kind (z i))
        (ins.saved (ptrValue d (ids i (out i).id) (cell i).val) le)) := by
  obtain ⟨_,_,_,x,_,_,⟨⟨rfl,rfl,observed,effect,_⟩,rx,hx⟩,more,_,rfl,rfl⟩ := run
  obtain ⟨y,⟨⟨rfl,rfl,rfl,observed',matched,_⟩,ry,hy⟩,rfl⟩ := Argument.eval_one _ more
  erw [hx,Option.bind_some,read_back rx] at observed
  erw [hy,Option.bind_some,read_back ry] at observed'
  refine ⟨rfl,effect,matched,?_,rfl⟩
  rw [Option.some.inj observed,Option.some.inj observed']
  rfl

theorem evaluated {ids : I → Blocks} {i le m tr last after vs}
    (run : (h.arguments extras ids both tick keeps).Eval i le m tr last after vs) :
    tr = E0 ∧ Effect (ids i) (out i) (cell i) (contents i) (z i) m after ∧
    ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) last after ∧
    vs = [scalarDatum d.kind (z i),scalarDatum d.kind (z i)] := by
  obtain ⟨quiet,effect,matched,values,_⟩ := h.ordered extras both tick keeps run
  exact ⟨quiet,effect,matched,values⟩

/-- A consumer of the two arguments receives both converted values and
the changed memory. No argument, frame or slot proof is left to it. -/
theorem executeArgs {ids : I → Blocks} {i xi g e le m f k}
    {base : RStore [StepCost,Storage]} {extra : RStore ctx.rs} {code : statement} {Q : Post}
    (start : h.entry ids i xi g e le m)
    (finish : ∀ last after, Effect (ids i) (out i) (cell i) (contents i) (z i) m after →
      ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) last after →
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

namespace Prepared.Second

/-- The reload runs the address tests and load. A second writer
performs address setup and the full dispatch with frame release. -/
def steps (tail : Second out ins) : Nat :=
  match tail with
  | .reload => ins.path.testsBound + 1
  | .write q start arg .. => (Actuals.computed q start arg).setupSteps + 7

def calls (tail : Second out ins) (writer consumer : ident) : List ident :=
  match tail with
  | .reload => [writer,consumer]
  | .write .. => [writer,writer,consumer]

/-- Keep the exact intermediate heap when the second operand writes.
The two stores can be into different blocks of the same heap. -/
def Effects (tail : Second out ins) (h : Prepared ctx fn ins out cell contents z)
    (ids : Blocks) (i : I) (m after : mem) : Prop :=
  match tail with
  | .reload => Effect ids (out i) (cell i) (contents i) (z i) m after
  | .write (value := value) _ _ _ other second =>
    ∃ mid, Effect ids (out i) (cell i) (contents i) (z i) m mid ∧
      Effect ids (other i) (second i) (h.updated i).contents (d.stored (value i)) mid after

theorem Effects.preserved {tail : Second out ins} {h : Prepared ctx fn ins out cell contents z}
    {ids i m mid after}
    (done : tail.Effects h ids i m mid)
    (kept : Mem.unchanged_on (fun b _ => Mem.valid_block mid b) mid after) :
    tail.Effects h ids i m after := by
  cases tail with
  | reload =>
    change Effect ids (out i) (cell i) (contents i) (z i) m mid at done
    exact done.preserved kept
  | write =>
    obtain ⟨_,left,right⟩ := done
    exact ⟨_,left,right.preserved kept⟩

end Prepared.Second

namespace Prepared
variable {ptr addr : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {path : Pointer d ptr} {q : Pointer d addr} {first start : I → Nat}
    {otherLen : I → Int} {other : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,otherLen i⟩}
    {second : ∀ i, Fin (otherLen i).toNat} {val value : I → d.Value}
    {rhs : CheckedScalarExpr (ScopedDraft scope) bindings d val .x86_64}
    {arg : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64}

/-- A call preserves the inputs of an independent pointer calculation,
even when both calculations will select the same object. -/
theorem keepsReady (h : Prepared ctx fn ins out cell contents z)
    {slot ids i le m tr mid changed}
    (done : h.resultAt slot ids i le m tr mid changed)
    (ready : q.Ready ((bindings i).inScope scope) (ids i) (other i) (start i) le m) :
    q.Ready ((bindings i).inScope scope) (ids i) (other i) (start i) mid changed := by
  obtain ⟨_,rfl,_,effect,_⟩ := done
  have root := Pointer.Ready.mk effect.world ready.ints ready.base
  apply Pointer.Ready.keep _ (Pointer.freshAt q (bindings i) _ (Nat.le_add_right _ _))
  cases ins with
  | locals => exact root
  | computed => exact root.keep (Pointer.freshAt q (bindings i) _ (Nat.le_add_right _ 5)) _

/-- The second slot can be written without clobbering the first.
Both calls also preserve all of the original caller slots. -/
theorem keepsSlot (h : Prepared ctx fn ins out cell contents z)
    {slot ids i le m tr mid changed}
    (done : h.resultAt slot ids i le m tr mid changed)
    (j : Nat) (lt : j < scope.length + slot.val) :
    PTree.get (tempId j) mid = PTree.get (tempId j) le := by
  obtain ⟨_,rfl,_⟩ := done
  refine (PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))).trans ?_
  cases ins with
  | locals => rfl
  | computed => exact PTree.gso _ _ (fun eq =>
      Nat.ne_of_lt (show j < scope.length + 5 by omega) (tempId_injective eq))

namespace ThenWrite
variable {h : Prepared ctx fn (.computed path first rhs) out cell contents z}
    (use : h.ThenWrite q start arg other second)

/-- The same source observation holds after all three returns, including
the consumer's frame release. -/
theorem initialized {ids i m after} (effects : use.tail.Effects h ids i m after) :
    Initialized ids after (out i) (cell i) (use.remaining i) ∧
    Initialized ids after (other i) (second i) (d.stored (value i)) := by
  obtain ⟨_,_,right⟩ := effects
  exact ⟨right.agree _ _ (use.known i),right.initialized⟩

def entry (_ : h.ThenWrite q start arg other second) (ids : I → Blocks) : Entry I :=
  fun i xi ge e le m => h.entry ids i xi ge e le m ∧
    q.Ready ((bindings i).inScope scope) (ids i) (other i) (start i) le m

theorem realize (i : I) (xi : ExternalCalls) (g : genv) (initial : mem)
    (linked : Resolves g empty_env h.symbol (.Internal h.definition)
      [ptrType d,scalarExprType d] (scalarExprType d)) :
    ∃ le m, use.entry (fun _ => frameBlock initial.nextblock) i xi g empty_env le m := by
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv g.genv_genv) initial).mp (h.valid i)
  obtain ⟨le,ready,next⟩ := (h.actuals.1.readyPair_iff use.defined i world).mpr (use.roots i)
  exact ⟨le,m,⟨linked,ready,agree,trivial⟩,next⟩

theorem fromImage (i : I) (xi : ExternalCalls) :
    ∃ le m, use.entry h.blocks i xi (globalenv h.image) empty_env le m :=
  use.realize i xi _ h.initial
    (function_resolves (fn := h.definition) rfl Pointer.callLayouts (PTree.gempty _ _))

theorem advance {ids i xi g e le m tr mid changed}
    (beginAt : use.entry ids i xi g e le m)
    (done : h.resultAt 0 ids i le m tr mid changed) :
    use.next.entry ids i xi g e mid changed :=
  ⟨beginAt.1.1,h.keepsReady done beginAt.2,done.2.2.2.1.agree,trivial⟩

variable (size : I → Nat) (extras : Rules ctx.rs)
    [Supports (storeFrameHistory (bytes d)) extras ctx.store] [SupportsPure extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : Limits ctx extras (.computed path first rhs))
    (two : Limits ctx extras (.computed q start arg))

/-- Both operand statements are exactly the assignments in the
sequence. Argument execution also preserves the first saved result. -/
def arguments (use : h.ThenWrite q start arg other second) (ids : I → Blocks) :
    Arguments ctx extras size (.cons d.type (.cons d.type .nil)) :=
  .cons (h.argumentAt extras 0 ids size tick one)
    (.cons (use.next.argumentAt extras 1 ids size tick two) .nil)

theorem ready {ids i xi g e le m} (initial : use.entry ids i xi g e le m) :
    (use.arguments size extras tick one two ids).Ready i xi g e le m := by
  refine ⟨initial.1,?_⟩
  rintro _ _ _ _ ⟨firstDone,_⟩
  refine ⟨Argument.ready_one _ (use.advance initial firstDone),?_⟩
  intro _ _ _ _ run
  obtain ⟨_,⟨secondDone,_⟩,_⟩ := Argument.eval_one _ run
  exact use.next.keepsSlot secondDone _ (Nat.lt_succ_self _)

theorem ordered {ids i le m tr last after vs}
    (run : (use.arguments size extras tick one two ids).Eval i le m tr last after vs) :
    tr = E0 ∧ vs = [scalarDatum d.kind (z i),scalarDatum d.kind (d.stored (value i))] ∧
    Certified.sequencePost (h.resultAt 0 ids) (use.next.resultAt 1 ids) i le m tr last after := by
  obtain ⟨_,mid,changed,_,_,_,⟨a,rx,hx⟩,more,_,rfl,rfl⟩ := run
  obtain ⟨_,⟨b,ry,hy⟩,rfl⟩ := Argument.eval_one _ more
  have left := a.2.2.1
  have right := b.2.2.1
  erw [hx,Option.bind_some,read_back rx] at left
  erw [hy,Option.bind_some,read_back ry] at right
  refine ⟨?_,?_,_,_,mid,changed,rfl,a,b⟩
  · rw [a.1,b.1]
    rfl
  · rw [Option.some.inj left,Option.some.inj right]

def beginAt (_ : h.ThenWrite q start arg other second) :=
  (h.assign extras h.blocks size tick one).withEntry
    (fun i _ _ _ le m => q.Ready ((bindings i).inScope scope) (h.blocks i) (other i) (start i) le m)

theorem covered : (use.beginAt size extras tick one).Covered := by
  refine ⟨h.domain,fun i => ?_⟩
  exact ⟨Main.noProviders,globalenv h.image,empty_env,use.fromImage i Main.noProviders⟩

def sequence (use : h.ThenWrite q start arg other second)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : Limits ctx extras (.computed path first rhs) := by intro _ _ _ _ ok; exact ok)
    (two : Limits ctx extras (.computed q start arg) := by intro _ _ _ _ ok; exact ok)
    (limits : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence use.both (use.beginAt size extras tick one)
    (use.next.assignAt extras 1 h.blocks size tick two)
    (use.covered size extras tick one)
    (fun _ _ _ _ _ _ initial _ _ _ result => use.advance initial result) tick limits

variable (limits : Certified.KeepsLimits extras ctx.store)

open LeanC.CExpr.ComputesScalar in
theorem dispatches :
    directCalls (use.sequence size extras tick one two limits).val = some [h.symbol,h.symbol] ∧
    directCalls h.definition.fn_body = some [] :=
  ⟨calls_seq h.single_call (use.next.single_call_at 1),rfl⟩

theorem targetBounds (a b : Actuals scope d I) :
    sequenceCost standard oneStepCosts (withExtras (base a) .nil) (withExtras (base b) .nil) =
      Resource.costs ⟨fun _ => a.setupSteps + b.setupSteps + 16⟩ ⟨fun _ => bytes d⟩ CResource.zero := by
  erw [base_cost,base_cost,released (a.setupSteps+7) (b.setupSteps+7) (bytes d) (bytes d),Nat.max_self]
  rw [show a.setupSteps+7+(b.setupSteps+7)+2 = a.setupSteps+b.setupSteps+16 by omega]

/-- Every matching entry executes both calls in order. A later store
can replace the first cell, while both returned values stay available.
Only one parameter frame is live at a time. -/
theorem run (i : I) (xi : ExternalCalls) (g : genv) (f : function) (k : cont)
    (e : env) (le : temp_env) (m : mem) (input : use.entry h.blocks i xi g e le m)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : Limits ctx extras (.computed path first rhs) := by intro _ _ _ _ ok; exact ok)
    (two : Limits ctx extras (.computed q start arg) := by intro _ _ _ _ ok; exact ok)
    (limits : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let code := (use.sequence size extras tick one two limits).val
    let initial := state.State f code k e le m
    Total xi g initial fun xs last =>
      (∃ final mid after, last = .State f .Sskip k e final after ∧
        Effect (h.blocks i) (out i) (cell i) (contents i) (z i) m mid ∧
        Effect (h.blocks i) (other i) (second i) (h.updated i).contents (d.stored (value i)) mid after ∧
        Initialized (h.blocks i) after (out i) (cell i) (use.remaining i) ∧
        Initialized (h.blocks i) after (other i) (second i) (d.stored (value i)) ∧
        path.Ready ((bindings i).inScope scope) (h.blocks i) (out i) (first i) final after ∧
        q.Ready ((bindings i).inScope scope) (h.blocks i) (other i) (start i) final after ∧
        (PTree.get (tempId scope.length) final).bind (readBack d.kind) = some (z i) ∧
        (PTree.get (tempId (scope.length+1)) final).bind (readBack d.kind) = some (d.stored (value i)) ∧
        ∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
      events xs = E0 ∧ Budget initial xs last (path.testsBound + q.testsBound + 22) (bytes d) 0 ∧
      extras.Holds ctx.store (size i) initial xs last := by
  intro code initial
  have pair := (use.sequence size extras tick one two limits).property
  apply Total.weaken (pair.2.2.2.2.2 i xi g f k e le m input)
  rintro xs last ⟨⟨_,_,done,_,_,_,_,tr,a,b⟩,charged⟩
  have cost := targetBounds (.computed path first rhs) (.computed q start arg)
  simp only [Actuals.setupSteps] at cost
  rw [show path.testsBound + 3 + (q.testsBound + 3) + 16 =
    path.testsBound + q.testsBound + 22 by omega] at cost
  have actual := (congrArg (fun bound =>
    (required extras).Holds (withExtras bound ctx.store) (size i) initial xs last) cost).mp charged
  obtain ⟨steps,space,more⟩ := actual
  have left := a.2.2.2.1
  have right := b.2.2.2.1
  refine ⟨⟨_,_,_,done,left,right,right.agree _ _ (use.known i),right.initialized,
    use.next.keepsReady b a.2.2.2.2,b.2.2.2.2,?_,b.2.2.1,?_⟩,?_,⟨steps,space.space,space.exit⟩,more⟩
  · rw [use.next.keepsSlot b _ (Nat.lt_succ_self _)]
    exact a.2.2.1
  · intro j lt
    exact (use.next.keepsSlot b j (Nat.lt_succ_of_lt lt)).trans (h.keepsSlot a j lt)
  · rw [tr,a.1,b.1]
    rfl

end ThenWrite
end Prepared

namespace Prepared.Second
def entry (tail : Second out ins) (h : Prepared ctx fn ins out cell contents z)
    (ok : tail.Pair h) (ids : I → Blocks) : Entry I := by
  cases tail with
  | reload => exact h.entry ids
  | write q start arg other second =>
    exact (show h.ThenWrite q start arg other second from ok).entry ids

theorem realize {tail : Second out ins} {h : Prepared ctx fn ins out cell contents z}
    (ok : tail.Pair h) (i : I) (xi : ExternalCalls) (g : genv) (initial : mem)
    (linked : Resolves g empty_env h.symbol (.Internal h.definition)
      [ptrType d,scalarExprType d] (scalarExprType d)) :
    ∃ le m, tail.entry h ok (fun _ => frameBlock initial.nextblock) i xi g empty_env le m := by
  cases tail with
  | reload => exact h.realize i xi g initial linked
  | write q start arg other second =>
    exact (show h.ThenWrite q start arg other second from ok).realize i xi g initial linked

end Prepared.Second

namespace Prepared.Applied
variable {J : Type w} {ret : ScalarDecl} {vs : J → ScalarDecl.Arguments [d,d]}
    {answers : J → ret.Value} {consumer : ScalarDecl.Body [d,d] ret vs answers}
    {ref : Consumer scope d ret} {input : I → J}
    {h : Prepared ctx fn ins out cell contents z}
    {tail : Second out ins} (use : h.Applied consumer ref input tail)

include use in
/-- Both arguments initialize their own position in the consumer frame.
The stored representations are valid for characters and floats too. -/
theorem values (i : I) :
    Parameters.actuals (frameBindings id (vs (input i)) 0) =
      [scalarDatum d.kind (z i),scalarDatum d.kind (tail.stored z i)] := by
  rw [use.actual]
  exact congr (congrArg List.cons (Binding.storage_datum (tempId 0) d (z i) (h.range i)))
    (congrArg (fun x => [x]) (Binding.storage_datum (tempId 1) d (tail.stored z i) (tail.range h.range i)))

def target (use : h.Applied consumer ref input tail) :
    PreparedReturn id [d,d] vs ret answers consumer.term.expr :=
  .scalar consumer use.ready

def calleeId (_ : h.Applied consumer ref input tail) : ident := tempId (scope.length+3)
def resultId (_ : h.Applied consumer ref input tail) : ident := tempId (scope.length+4)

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
  tail.entry h use.pair ids i xi ge e le m ∧ Resolves ge e use.calleeId (.Internal use.target.fn)
    [scalarExprType d,scalarExprType d] (scalarExprType ret)

theorem fromImage (i : I) (xi : ExternalCalls) :
    ∃ le m, use.entry use.blocks i xi (globalenv use.linked) empty_env le m := by
  obtain ⟨le,m,init⟩ := Second.realize use.pair i xi _ use.initial use.resolves.1
  exact ⟨le,m,init,use.resolves.2⟩

variable (extras : Rules ctx.rs) [Supports (storeFrameHistory (bytes d)) extras ctx.store]
    [SupportsPure extras ctx.store]
    (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Prepared.Limits ctx extras ins)

def args :
    Arguments ctx extras (fun i => offset d (len i).toNat) (.cons d.type (.cons d.type .nil)) := by
  cases tail with
  | reload => exact h.arguments extras ids use.both tick keeps
  | write q start arg other second =>
    have pair : h.ThenWrite q start arg other second := use.pair
    exact pair.arguments _ extras tick keeps (show Prepared.Limits ctx extras (.computed q start arg) from keeps) ids

theorem original : (use.args extras ids tick keeps).terms =
    parameterTerms id [d,d] (operands fn ins (tail.term fn)) := by
  cases tail <;> funext j <;> match j with
  | ⟨0,_⟩ => rfl
  | ⟨1,_⟩ => rfl

theorem types : (use.args extras ids tick keeps).types = [scalarExprType d,scalarExprType d] := by
  cases tail <;> rfl

theorem argsReady {i xi ge e le m} (start : use.entry ids i xi ge e le m) :
    (use.args extras ids tick keeps).Ready i xi ge e le m := by
  cases tail with
  | reload => exact h.ready extras use.both tick keeps start.1
  | write q start' arg other second =>
    have pair : h.ThenWrite q start' arg other second := use.pair
    exact pair.ready _ extras tick keeps
      (show Prepared.Limits ctx extras (.computed q start' arg) from keeps) start.1

/-- The enclosing call reads the saved argument values. Its entry heap
can contain a different value at the first argument's destination. -/
theorem ordered {i le m tr last after vs}
    (run : (use.args extras ids tick keeps).Eval i le m tr last after vs) :
    tr = E0 ∧ vs = [scalarDatum d.kind (z i),scalarDatum d.kind (tail.stored z i)] ∧
    tail.Effects h (ids i) i m after ∧
    ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) last after ∧
    PTree.get (tempId scope.length) last = some (scalarDatum d.kind (z i)) ∧
    PTree.get (tempId (scope.length+1)) last = some (scalarDatum d.kind (tail.stored z i)) ∧
    ∀ j, j < scope.length → PTree.get (tempId j) last = PTree.get (tempId j) le := by
  cases tail with
  | reload =>
    obtain ⟨quiet,effect,root,vals,rfl⟩ := h.ordered extras use.both tick keeps (ids := ids) run
    refine ⟨quiet,vals,effect,root,?_,PTree.gss _ _ _,?_⟩
    · erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_succ_self _) (tempId_injective eq)),PTree.gss]
    · intro j lt
      erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_succ_of_lt lt)
        (tempId_injective eq)),PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))]
      exact ins.saved_slot _ le j lt
  | write q start arg other second =>
    have pair : h.ThenWrite q start arg other second := use.pair
    obtain ⟨quiet,vals,_,_,_,_,_,a,b⟩ := pair.ordered _ extras tick keeps
      (show Prepared.Limits ctx extras (.computed q start arg) from keeps) (ids := ids) run
    refine ⟨quiet,vals,⟨_,a.2.2.2.1,b.2.2.2.1⟩,pair.next.keepsReady b a.2.2.2.2,?_,?_,?_⟩
    · rw [pair.next.keepsSlot b _ (Nat.lt_succ_self _),a.2.1]
      exact PTree.gss _ _ _
    · rw [b.2.1]
      exact PTree.gss _ _ _
    · intro j lt
      exact (pair.next.keepsSlot b j (Nat.lt_succ_of_lt lt)).trans (h.keepsSlot a j lt)

variable [Supports (frameHistory (Parameters.frameSize id [d,d])) extras ctx.store]

/-- The shared frame call consumes the saved registers. The source
expression and its argument types must match the delivered statement. -/
def assign (use : h.Applied consumer ref input tail) :=
  use.target.call (ctx := ctx) (fun i => offset d (len i).toNat) extras ref use.resources use.accounted
    (use.args extras ids tick keeps) (fun i j => input i = j) use.calleeId use.resultId
    use.symbols.2 (fun _ => tick _)
    (congrArg ((CFunc.withParameters consumer use.ready).invoke ref rfl)
      (use.original extras ids tick keeps)) (use.types extras ids tick keeps)

open LeanC.CExpr.ComputesScalar in
/-- The source inventory lists the consumer first. Move it after its
operands, keeping their order, and inspect every generated branch. -/
theorem dispatches :
    directCalls (use.assign extras ids tick keeps).code = some (tail.calls h.symbol use.calleeId) ∧
    directCalls h.definition.fn_body = some [] ∧ directCalls use.target.fn.fn_body = some [] ∧
    let sites := exprCalls use.source
    (sites.drop 1 ++ sites.take 1).map (fun site => use.slotMap site.slot) =
      (tail.calls h.symbol use.calleeId).map some := by
  refine ⟨?_,rfl,rfl,?_⟩
  · let as := use.args extras ids tick keeps
    have invoke : directCalls (callCode (some use.resultId) use.calleeId as.types
        (scalarExprType ret) as.registers) = some [use.calleeId] := rfl
    cases tail with
    | reload =>
      have read : directCalls (ins.path.readCode (tempId (scope.length+1))) = some [] :=
        ins.path.emit_no_calls _ (fun _ => rfl)
      exact calls_seq h.single_call (calls_seq read invoke)
    | write q start arg other second =>
      have pair : h.ThenWrite q start arg other second := use.pair
      exact calls_seq h.single_call (calls_seq (pair.next.single_call_at 1) invoke)
  · rw [use.sites]
    cases tail with
    | reload =>
      have empty : exprCalls ((Second.reload (out := out) (args := ins)).term fn) = [] := ins.path.no_calls
      rw [empty]
      exact congr (congrArg List.cons use.symbols.1.1)
        (congrArg (fun id => [id]) use.symbols.2.1)
    | write q start arg other second =>
      simp only [Second.term,Actuals.call_sites]
      exact congr (congrArg List.cons use.symbols.1.1) (congr (congrArg List.cons use.symbols.1.1)
        (congrArg (fun id => [id]) use.symbols.2.1))

theorem admitted {i xi ge e le m} (start : use.entry ids i xi ge e le m) :
    (use.assign extras ids tick keeps).entry i xi ge e le m := by
  refine ⟨?_,use.argsReady extras ids tick keeps start,?_⟩
  · erw [use.types extras ids tick keeps]
    exact start.2
  intro tr mid changed vals run
  exact ⟨_,rfl,(use.ordered extras ids tick keeps run).2.1.trans (use.values i).symm⟩

theorem covered : (use.assign extras use.blocks tick keeps).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨le,m,start⟩ := use.fromImage i Main.noProviders
  exact ⟨_,_,_,le,m,use.admitted extras _ tick keeps start⟩

theorem bounds : (use.assign extras ids tick keeps).bounds =
    Resource.costs ⟨fun _ => ins.setupSteps + 7 + (tail.steps + 4 + 2) + 2⟩ ⟨fun _ => bytes d⟩ CResource.zero := by
  have le : Parameters.frameSize id [d,d] ≤ bytes d := by
    change stride d + stride d ≤ 8 + stride d
    apply Nat.add_le_add_right
    cases d with
    | integer k => cases k with
      | character => decide
      | fixed k => cases k <;> decide
    | floating f => cases f <;> decide
  cases tail with
  | reload =>
    change sequenceCost standard oneStepCosts (Prepared.base ins)
      (sequenceCost standard oneStepCosts (testedCosts ins.path.testsBound)
        (invocationCost standard oneStepCosts (costsFor (Parameters.frameSize id [d,d])))) = _
    erw [base_cost,invocationReleased 2 (Parameters.frameSize id [d,d]),
      released (ins.path.testsBound+1) 4 0 (Parameters.frameSize id [d,d]),Nat.zero_max,
      released (ins.setupSteps+7) (ins.path.testsBound+1+4+2) (bytes d)
        (Parameters.frameSize id [d,d]),Nat.max_eq_left le]
    rfl
  | @write _ _ _ _ _ path first rhs q start arg otherLen other second =>
    let left := Actuals.computed path first rhs
    let right := Actuals.computed q start arg
    change sequenceCost standard oneStepCosts (Prepared.base left)
      (sequenceCost standard oneStepCosts (Prepared.base right)
        (invocationCost standard oneStepCosts (costsFor (Parameters.frameSize id [d,d])))) = _
    erw [base_cost,base_cost,invocationReleased 2 (Parameters.frameSize id [d,d]),
      released (right.setupSteps+7) 4 (bytes d) (Parameters.frameSize id [d,d]),Nat.max_eq_left le,
      released (left.setupSteps+7) (right.setupSteps+7+4+2) (bytes d) (bytes d),Nat.max_self]
    rfl

omit [Supports (frameHistory (Parameters.frameSize id [d,d])) extras ctx.store] in
theorem extraCost : ((use.args extras ids tick keeps).context ctx.store).store =
    sequenceCost extras ctx.store ctx.store (sequenceCost extras ctx.store ctx.store
      (invocationCost extras ctx.store ctx.store)) := by
  cases tail <;> rfl

/-- The caller code is independent of the block map witnessing its heap. -/
theorem same_code :
    (use.assign extras ids tick keeps).code = (use.assign extras use.blocks tick keeps).code := by
  cases tail <;> rfl

/-- The same extension law must cover both operands and the consumer. -/
def Limits (ctx : ScopedDraft scope) (extras : Rules ctx.rs) :=
  ∀ n s xs t, extras.Holds (sequenceCost extras ctx.store ctx.store
    (sequenceCost extras ctx.store ctx.store (invocationCost extras ctx.store ctx.store))) n s xs t →
    extras.Holds ctx.store n s xs t

/-- Both operands finish before the consumer enters its frame. On return
the source heap still describes memory, both operands are saved, and
the result has the consumer's own type and stored representation. -/
def Execution (use : h.Applied consumer ref input tail) (extras : Rules ctx.rs) (ids : I → Blocks)
    (i : I) (code : statement) (ge : genv) (e : env) (m : mem) (xi : ExternalCalls)
    (f : function) (k : cont) (le : temp_env) :=
    let start := state.State f code k e le m
    Total xi ge start fun xs last =>
      (∃ final mid after, last = .State f .Sskip k e final after ∧
        tail.Effects h (ids i) i m mid ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block mid b) mid after ∧
        tail.Effects h (ids i) i m after ∧
        ins.path.Ready ((ins.env i).inScope scope) (ids i) (out i) (ins.start cell i) final after ∧
        (PTree.get use.resultId final).bind (readBack ret.kind) = some (ret.stored (answers (input i))) ∧
        PTree.get (tempId scope.length) final = some (scalarDatum d.kind (z i)) ∧
        PTree.get (tempId (scope.length+1)) final = some (scalarDatum d.kind (tail.stored z i)) ∧
        ∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
      events xs = E0 ∧ Budget start xs last (ins.setupSteps + 7 + (tail.steps + 4 + 2) + 2) (bytes d) 0 ∧
      extras.Holds ctx.store (offset d (len i).toNat) start xs last

theorem implements (fits : Limits ctx extras) {i xi ge f k e le m}
    (start : use.entry ids i xi ge e le m) :
    use.Execution extras ids i (use.assign extras ids tick keeps).code ge e m xi f k le := by
  let op := use.assign extras ids tick keeps
  apply Total.weaken (op.guarantees i xi ge f k e le m (use.admitted extras ids tick keeps start))
  rintro xs last ⟨⟨_,after,done,first,mid,changed,vals,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost,extra⟩
  obtain ⟨rfl,_,effect,matched,left,right,slots⟩ := use.ordered extras ids tick keeps ev
  have final := effect.preserved same
  erw [use.extraCost extras ids tick keeps] at extra
  unfold Certified.steps Certified.space at cost
  rw [show op.bounds = _ from use.bounds extras ids tick keeps] at cost
  refine ⟨⟨_,_,_,done,effect,same,final,?_,?_,?_,?_,?_⟩,tr,cost,fits _ _ _ _ extra⟩
  · exact (Pointer.Ready.mk (matched.world.unchanged same) matched.ints matched.base).keep
      (Pointer.freshAt ins.path (ins.env i) _ (Nat.le_add_right _ 4)) _
  · erw [PTree.gss,returned,Option.bind_some]
    exact read_back (ret.stored_range _)
  · erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_add_of_pos_right (by decide : 0 < 4))
      (tempId_injective eq))]
    exact left
  · erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.add_lt_add_left (by decide : 1 < 4) _)
      (tempId_injective eq))]
    exact right
  · intro j lt
    erw [PTree.gso _ _ (fun eq => Nat.ne_of_lt (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ 4))
      (tempId_injective eq))]
    exact slots j lt

/-- Instantiate the statement and both functions from the admitted
source. Every input has an entry in this image. The same code works
with any other compatible linking and choice of heap blocks. -/
def deliver (use : h.Applied consumer ref input tail) (extras : Rules ctx.rs)
    [Supports (storeFrameHistory (bytes d)) extras ctx.store] [SupportsPure extras ctx.store]
    [Supports (frameHistory (Parameters.frameSize id [d,d])) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Prepared.Limits ctx extras ins := by intro _ _ _ _ ok; exact ok)
    (fits : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :
    {code : statement // code = (use.assign extras use.blocks tick keeps).code ∧
      CExpr.ResourceProof ctx use.source ∧
      (∀ i xi, ∃ le m, use.entry use.blocks i xi (globalenv use.linked) empty_env le m) ∧
      ∀ ids i xi ge f k e le m, use.entry ids i xi ge e le m →
        use.Execution extras ids i code ge e m xi f k le} :=
  ⟨(use.covered extras tick keeps).deliver.val,rfl,use.resources,use.fromImage,
    fun ids i xi ge f k e le m start => by
      change use.Execution extras ids i (use.assign extras use.blocks tick keeps).code ge e m xi f k le
      rw [← use.same_code extras ids tick keeps]
      exact use.implements extras ids tick keeps fits start⟩

end Prepared.Applied

namespace Evaluation
open LeanC.CExpr.ComputesScalar

variable {κ : IntKind}
    {writer : FunctionRef scope (fixedDecl κ)}
    {root : CVarRef (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {inputs : I → IntegerBindings} {start : I → Nat}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨fixedDecl κ,len i⟩}
    {α : Type} [IsCType α] {term : CExpr (ScopedDraft scope) α}
    {initial final : I → Contents} {answer : Result κ I α}
    {run : Evaluation writer root inputs ref start term initial final answer}

/-- Each level reserves a scalar slot and an address slot. The writer
symbol occupies the third position at level zero. -/
def firstSlot (scope : List Type) (level : Nat) := scope.length + 3 * level

def resultSlot (scope : List Type) (level : Nat) : {α : Type} → Result κ I α → Nat
  | _, .number _ => firstSlot scope level
  | _, .address _ => firstSlot scope level + 1

theorem slots_apart (scope : List Type) (j k : Nat) :
    tempId (firstSlot scope j) ≠ tempId (firstSlot scope k + 1) ∧
    tempId (firstSlot scope j) ≠ writerId scope ∧
    tempId (firstSlot scope k + 1) ≠ writerId scope := by
  unfold firstSlot writerId
  refine ⟨?_,?_,?_⟩ <;> intro eq <;> have := tempId_injective eq <;> omega

private def addressTemp (scope : List Type) (κ : IntKind) (n : Nat) :=
  expr.Etempvar (tempId (firstSlot scope n + 1)) (ptrType (fixedDecl κ))

private def valueTemp (scope : List Type) (κ : IntKind) (n : Nat) :=
  expr.Etempvar (tempId (firstSlot scope n)) (intType κ)

/-- Keep the selected address while evaluating the other operand one
level deeper. Calls and loads write to the scalar slot. -/
private def emit {α : Type} [IsCType α] {term : CExpr (ScopedDraft scope) α}
    {initial final : I → Contents} {answer : Result κ I α}
    (run : Evaluation writer root inputs ref start term initial final answer) (n : Nat) : statement :=
  match run with
  | .integer a => .Sset (tempId (firstSlot scope n)) (lowerInteger a.term.tree)
  | .base => .Sset (tempId (firstSlot scope n + 1)) (pointer root)
  | .read a _ => .Ssequence (a.emit n)
      (.Sset (tempId (firstSlot scope n)) (Pointer.loadCode (fixedDecl κ) (addressTemp scope κ n)))
  | .shift a b .. => .Ssequence (a.emit n) (.Ssequence (b.emit (n+1))
      (.Sset (tempId (firstSlot scope n + 1))
        (addCode (fixedDecl κ) (addressTemp scope κ n) (valueTemp scope κ (n+1)))))
  | .call a b => .Ssequence (a.emit n) (.Ssequence (b.emit (n+1))
      (writerCall (fixedDecl κ) (writerId scope) (tempId (firstSlot scope n))
        [addressTemp scope κ n,valueTemp scope κ (n+1)]))

private theorem dispatches (run : Evaluation writer root inputs ref start term initial final answer) (n : Nat) :
    directCalls (run.emit n) = some (List.replicate run.calls (writerId scope)) := by
  induction run generalizing n with
  | integer | base => rfl
  | read a _ ih =>
    simp only [emit,calls,directCalls,ih,List.append_nil]
  | shift _ _ _ _ left right =>
    simp only [emit,calls,directCalls,left,right,List.append_nil,List.replicate_append_replicate]
  | call a b left right =>
    simp only [emit,calls,writerCall,callCode,directCalls,left,right,← List.append_assoc,
      List.replicate_append_replicate,List.replicate_succ']

private def seqBudget (a b : Nat × Nat) := (a.1 + b.1 + 2, max a.2 b.2)

def budget {α : Type} [IsCType α] {term : CExpr (ScopedDraft scope) α}
    {initial final : I → Contents} {answer : Result κ I α}
    (run : Evaluation writer root inputs ref start term initial final answer) : Nat × Nat :=
  match run with
  | .integer _ | .base => (1,0)
  | .read a _ => seqBudget a.budget (1,0)
  | .shift a b .. => seqBudget a.budget (seqBudget b.budget (1,0))
  | .call a b => seqBudget a.budget (seqBudget b.budget (7,bytes (fixedDecl κ)))

/-- Operand frames are released before dispatch, so nesting changes
the number of steps but never stacks two active writer frames. -/
theorem peak (run : Evaluation writer root inputs ref start term initial final answer) :
    run.budget.2 = if run.calls = 0 then 0 else bytes (fixedDecl κ) := by
  induction run with
  | integer | base => rfl
  | read _ _ ih => simp only [budget,seqBudget,calls,Nat.max_zero,ih]; rfl
  | shift _ _ _ _ l r =>
    simp only [budget,seqBudget,calls,l,r,Nat.max_zero]
    split <;> split <;> simp_all only [Nat.add_eq_zero_iff,and_self,false_and,and_false,
      ↓reduceIte,Nat.max_zero,Nat.zero_max,Nat.max_self]
  | call _ _ l r =>
    simp only [budget,seqBudget,calls,l,r,Nat.succ_ne_zero,↓reduceIte]
    split <;> split <;> simp only [Nat.zero_max,Nat.max_self]

/-- Retain the intermediate memories, including every frame entry,
store and release in both operand computations. -/
def Effects {α : Type} [IsCType α] {term : CExpr (ScopedDraft scope) α}
    {initial final : I → Contents} {answer : Result κ I α}
    (run : Evaluation writer root inputs ref start term initial final answer)
    (ids : Blocks) (i : I) (m after : mem) : Prop :=
  match run with
  | .integer _ | .base => after = m
  | .read a _ => a.Effects ids i m after
  | .shift a b .. => ∃ mid, a.Effects ids i m mid ∧ b.Effects ids i mid after
  | @Evaluation.call _ _ _ _ _ _ _ _ _ _ _ _ _ _ current z cell a b =>
    ∃ mid ready, a.Effects ids i m mid ∧ b.Effects ids i mid ready ∧
      Effect ids (ref i) (cell i) (current i) (z i) ready after

/-- Protect every live byte outside the source write positions, even
where the input contents made no assertion about a stored value. -/
theorem Effects.outside {ids i m after} (outcome : run.Effects ids i m after)
    (P : block → Z → Prop) (live : ∀ b x, P b x → Mem.valid_block m b)
    (apart : ∀ j ∈ run.destinations i, ∀ x,
      (offset (fixedDecl κ) j : Int) ≤ intOfZ x ∧
      intOfZ x < (offset (fixedDecl κ) j : Int) + stride (fixedDecl κ) → ¬P (ids (ref i).id) x) :
    Mem.unchanged_on P m after := by
  induction run generalizing m after with
  | integer | base =>
    change after = m at outcome
    exact outcome.symm ▸ Mem.unchanged_on_refl _ _
  | read _ _ ih => exact ih outcome live apart
  | shift _ _ _ _ left right =>
    obtain ⟨mid,a,b⟩ := outcome
    have first := left a live (fun j h => apart j (List.mem_append_left _ h))
    exact Mem.unchanged_on_trans _ _ _ _ first
      (right b (fun p x h => Mem.valid_block_unchanged_on _ _ _ _ first (live p x h))
        (fun j h => apart j (List.mem_append_right _ h)))
  | call _ _ left right =>
    obtain ⟨mid,ready,a,b,store⟩ := outcome
    have first := left a live
      (fun j h => apart j (List.mem_append_left _ (List.mem_append_left _ h)))
    have second := right b (fun p x h => Mem.valid_block_unchanged_on _ _ _ _ first (live p x h))
      (fun j h => apart j (List.mem_append_left _ (List.mem_append_right _ h)))
    have both := Mem.unchanged_on_trans _ _ _ _ first second
    exact Mem.unchanged_on_trans _ _ _ _ both (store.outside P
      (fun p x h => Mem.valid_block_unchanged_on _ _ _ _ both (live p x h))
      (apart _ (List.mem_append_right _ (.head _))))

def datum (b : block) (i : I) : {α : Type} → Result κ I α → val
  | _, .number z => intValue κ (z i)
  | _, .address pos => ptrValue (fixedDecl κ) b (pos i)

def entry (_run : Evaluation writer root inputs ref start term initial final answer) (ids : Blocks) :
    Entry I := fun i _ g e le m =>
  Resolves g e (writerId scope) (.Internal (implementation (fixedDecl κ)))
    [ptrType (fixedDecl κ),intType κ] (intType κ) ∧
    Pointer.Ready (.var root) ((inputs i).inScope scope) ids (ref i) (start i) le m ∧
    Agrees (heap i) (initial i) ids m


structure Outcome (run : Evaluation writer root inputs ref start term initial final answer)
    (ids : Blocks) (i : I) (n : Nat) (le : temp_env) (m : mem) (last : temp_env) (after : mem) : Prop where
  held : PTree.get (tempId (resultSlot scope n answer)) last = some (datum (ids (ref i).id) i answer)
  range : Valid (len i).toNat i answer
  kept : ∀ j, j < firstSlot scope n → PTree.get (tempId j) last = PTree.get (tempId j) le
  effects : run.Effects ids i m after
  world : Realizes (heap i) ids after
  agree : Agrees (heap i) (final i) ids after

def result (run : Evaluation writer root inputs ref start term initial final answer)
    (ids : Blocks) (i : I) (n : Nat) (le : temp_env) (m : mem) : Post :=
  fun tr last after => tr = E0 ∧ run.Outcome ids i n le m last after

theorem Outcome.observe {a : CExpr (ScopedDraft scope) (fixedDecl κ).type} {z}
    {ev : Evaluation writer root inputs ref start a initial final (.number z)}
    {ids i n le m last after} (done : ev.Outcome ids i n le m last after) :
    (PTree.get (tempId (firstSlot scope n)) last).bind (observeInt κ) = some (z i) := by
  erw [done.held,Option.bind_some]
  exact observe_int (k := κ) (x := z i) done.range

theorem Outcome.address {a : CExpr (ScopedDraft scope) (CPointerType (fixedDecl κ).type)} {pos}
    {ev : Evaluation writer root inputs ref start a initial final (.address pos)}
    {ids i n le m last after} (done : ev.Outcome ids i n le m last after) :
    PTree.get (tempId (firstSlot scope n + 1)) last = some (ptrValue (fixedDecl κ) (ids (ref i).id) (pos i)) ∧
    Pointer.Address ids (ref i) (pos i) after :=
  ⟨done.held,.ofBound done.world done.range⟩

/-- A later operand sees all writes and all source bindings of the earlier
one. Its own scratch slots begin above the earlier result. -/
theorem Outcome.advance {β : Type} [IsCType β] {b : CExpr (ScopedDraft scope) β}
    {more : I → Contents} {v : Result κ I β}
    {ids i n le m last after xi g e}
    (done : run.Outcome ids i n le m last after)
    (prior : run.entry ids i xi g e le m)
    (next : Evaluation writer root inputs ref start b final more v) :
    next.entry ids i xi g e last after := by
  have fresh : scope.length ≤ firstSlot scope n := Nat.le_add_right _ _
  refine ⟨prior.1,⟨done.world,?_,?_⟩,done.agree⟩
  · intro j t z found
    exact (done.kept j (Nat.lt_of_lt_of_le (IntegerBindings.inScope_slot found).1 fresh)).trans
      (prior.2.1.ints j t z found)
  · exact (done.kept root.toNat
      (Nat.lt_of_lt_of_le (List.getElem?_eq_some_iff.mp root.declared).1 fresh)).trans prior.2.1.base

private def cost (a : Nat × Nat) :=
  Resource.costs ⟨fun _ => a.1⟩ ⟨fun _ => a.2⟩ CResource.zero

private def observed (g : genv) (d : ScalarDecl) (b : block) (js : List Nat)
    (s : state) (P : Post) (xs : History) (last : temp_env) (after : mem) :=
  P (events xs) last after ∧ Stores g d b ((E0,s)::xs) js

private theorem set {extras : Rules ctx.rs} {g f c e le m size xi id value code P d block}
    (eval : ExactValue g e le m code value)
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    (done : P E0 (PTree.set id value le) m) :
    ExecutesRecorded (required extras) (withExtras (cost (1,0)) ctx.store)
      size xi g f c e le m (.Sset id code)
      (observed g d block [] (.State f (.Sset id code) c e le m) P) := by
  apply ExecutesRecorded.set eval (tick _ _ rfl)
  exact ⟨done,.skip trivial (.skip trivial .nil)⟩

private theorem compose {extras : Rules ctx.rs} {a b : Nat × Nat} {p q : statement}
    {size xi ge f k e le m} {P Q : Post} {d block is js all}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    (keeps : Certified.KeepsLimits extras ctx.store)
    (first : ExecutesRecorded (required extras) (withExtras (cost a) ctx.store)
      size xi ge f (.Kseq q k) e le m p
      (observed ge d block is (.State f p (.Kseq q k) e le m) P))
    (split : all = is ++ js)
    (second : ∀ tr mid changed, P tr mid changed →
      ExecutesRecorded (required extras) (withExtras (cost b) ctx.store) size xi ge f k e mid changed q
        (observed ge d block js (.State f q k e mid changed)
          (fun rest => Q (CompCert4Lean.Common.Events.Eapp tr rest)))) :
    ExecutesRecorded (required extras) (withExtras (cost (seqBudget a b)) ctx.store)
      size xi ge f k e le m (.Ssequence p q)
      (observed ge d block all (.State f (.Ssequence p q) k e le m) Q) := by
  subst all
  have seq := ExecutesRecorded.seq (right := withExtras (cost b) ctx.store) (after := observed ge d block (is ++ js)
    (.State f (.Ssequence p q) k e le m) Q) tick first
  rw [← sequence_split,show sequenceCost standard oneStepCosts (cost a) (cost b) =
    cost (seqBudget a b) from released a.1 b.1 a.2 b.2] at seq
  apply Total.weaken (seq ?_)
  · rintro xs t ⟨done,steps,space,more⟩
    exact ⟨done,steps,space,keeps _ _ _ _ more⟩
  rintro xs mid changed ⟨out,left⟩
  apply Total.weaken (second _ _ _ out)
  rintro ys _ ⟨⟨last,after,rfl,result,right⟩,costs⟩
  refine ⟨⟨_,_,rfl,?_,.skip trivial (left.append right)⟩,costs⟩
  rw [events,events_append]
  exact result

private theorem assigned {ids i n le m last after}
    (range : Valid (len i).toNat i answer)
    (saved : ∀ j, j < firstSlot scope n → PTree.get (tempId j) last = PTree.get (tempId j) le)
    (effects : run.Effects ids i m after) (world : Realizes (heap i) ids after)
    (agree : Agrees (heap i) (final i) ids after) :
    run.result ids i n le m E0
      (PTree.set (tempId (resultSlot scope n answer)) (datum (ids (ref i).id) i answer) last) after := by
  refine ⟨rfl,PTree.gss _ _ _,range,?_,effects,world,agree⟩
  have lower : firstSlot scope n ≤ resultSlot scope n answer := by
    cases answer
    · exact Nat.le_refl _
    · exact Nat.le_succ _
  exact fun j lt => (PTree.gso _ _ (fun eq =>
    Nat.ne_of_lt (Nat.lt_of_lt_of_le lt lower) (tempId_injective eq))).trans (saved j lt)

variable (extras : Rules ctx.rs) [Supports (storeFrameHistory (bytes (fixedDecl κ))) extras ctx.store]

private theorem invoke {i : I} {g e le m size xi f c} {ids : Blocks} {n : Nat}
    {cell : Fin (len i).toNat} {z : Int} {P : Post}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    (pay : KeepsCall ctx extras)
    (linked : Resolves g e (writerId scope) (.Internal (implementation (fixedDecl κ)))
      [ptrType (fixedDecl κ),intType κ] (intType κ))
    (ptr : PTree.get (tempId (firstSlot scope n + 1)) le = some (ptrValue (fixedDecl κ) (ids (ref i).id) cell.val))
    (arg : PTree.get (tempId (firstSlot scope (n+1))) le = some (intValue κ z))
    (range : InRange κ z) (world : Realizes (heap i) ids m)
    (agree : Agrees (heap i) (initial i) ids m)
    (done : ∀ after, Effect ids (ref i) cell (initial i) z m after →
      P E0 (PTree.set (tempId (firstSlot scope n)) (intValue κ z) le) after) :
    ExecutesRecorded (required extras) (withExtras (cost (7,bytes (fixedDecl κ))) ctx.store)
      size xi g f c e le m (writerCall (fixedDecl κ) (writerId scope) (tempId (firstSlot scope n))
        [addressTemp scope κ n,valueTemp scope κ (n+1)])
      (observed g (fixedDecl κ) (ids (ref i).id) [cell.val]
        (.State f (writerCall (fixedDecl κ) (writerId scope) (tempId (firstSlot scope n))
          [addressTemp scope κ n,valueTemp scope κ (n+1)]) c e le m) P) := by
  have go : ExecutesRecorded (required extras)
      (withExtras (invocationCost standard oneStepCosts (storeFrameCosts (bytes (fixedDecl κ))))
        (invocationCost extras ctx.store ctx.store))
      size xi g f c e le m (writerCall (fixedDecl κ) (writerId scope) (tempId (firstSlot scope n))
        [addressTemp scope κ n,valueTemp scope κ (n+1)])
        (fun xs l t => P (events xs) l t ∧ Stores g (fixedDecl κ) (ids (ref i).id) xs [cell.val]) := by
    exact writerDispatch (ctx := ctx) (addr := ref i) (cell := cell) (z := z) tick linked
      (.cons (temp_exact _ ptr) rfl (.cons (temp_exact _ arg) (cast (d := fixedDecl κ) range m) .nil))
      range world agree done
  rw [show invocationCost standard oneStepCosts (storeFrameCosts (bytes (fixedDecl κ))) =
    cost (7,bytes (fixedDecl κ)) from invocationReleased 5 _] at go
  apply Total.weaken go
  rintro xs t ⟨⟨_,_,eq,result,log⟩,steps,space,more⟩
  exact ⟨⟨_,_,eq,result,.skip trivial log⟩,steps,space,pay _ _ _ _ more⟩


/-- Every operand runs against the heap left by its predecessors. The
slot guarantee includes a saved destination even if the value rewrites
the element from which that destination was computed. -/
private theorem execute (run : Evaluation writer root inputs ref start term initial final answer)
    {ids i size xi g f c e le m} (n : Nat)
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    (keeps : Certified.KeepsLimits extras ctx.store) (pay : KeepsCall ctx extras)
    (inside : start i ≤ (len i).toNat) (beginAt : run.entry ids i xi g e le m) :
    ExecutesRecorded (required extras) (withExtras (cost run.budget) ctx.store)
      size xi g f c e le m (run.emit n)
      (observed g (fixedDecl κ) (ids (ref i).id) (run.destinations i)
        (.State f (run.emit n) c e le m) (run.result ids i n le m)) := by
  induction run generalizing n le m c with
  | integer a =>
    obtain ⟨range,_,exact⟩ := (integer_lowering a.inScope).evaluate i
    apply set (exact beginAt.2.1.ints g e m) tick
    exact assigned range (fun _ _ => rfl) rfl beginAt.2.1.world beginAt.2.2
  | base =>
    apply set (temp_exact (ptrType (fixedDecl κ)) beginAt.2.1.base) tick
    exact assigned inside (fun _ _ => rfl) rfl beginAt.2.1.world beginAt.2.2
  | @read _ _ _ _ cell ptr known ih =>
    simp only [emit,budget,destinations]
    apply compose (b := (1,0)) (js := []) tick keeps (ih n beginAt) (List.append_nil _).symm
    rintro _ mid changed ⟨rfl,done⟩
    have init := done.agree (ref i) (cell i) (known i)
    have read := done.world.read init (ge := g) (e := e)
      (temp_exact (ptrType (fixedDecl κ)) done.held)
    apply set read tick
    exact assigned init.range done.kept done.effects done.world done.agree
  | shift ptr amount step inside' left right =>
    simp only [emit,budget,destinations]
    apply compose (b := seqBudget amount.budget (1,0)) tick keeps (left n beginAt) rfl
    rintro _ mid changed ⟨rfl,one⟩
    apply compose (b := (1,0)) (js := []) tick keeps
      (right (n+1) (one.advance beginAt amount)) (List.append_nil _).symm
    rintro _ last after ⟨rfl,two⟩
    have saved := (two.kept (firstSlot scope n + 1) (by unfold firstSlot; omega)).trans one.held
    have add := shift_exact (d := fixedDecl κ) (kind := κ) (ge := g) (e := e) (m := after)
      (temp_exact (ptrType (fixedDecl κ)) saved) rfl (temp_exact (intType κ) two.held)
      rfl two.range (step i)
    apply set add tick
    exact assigned (inside' i) (fun j lt => (two.kept j (by unfold firstSlot at lt ⊢; omega)).trans (one.kept j lt))
      ⟨_,one.effects,two.effects⟩ two.world two.agree
  | @call _ _ _ _ out z cell ptr arg left right =>
    simp only [emit,budget,destinations]
    apply compose (b := seqBudget arg.budget (7,bytes (fixedDecl κ))) tick keeps (left n beginAt) (List.append_assoc _ _ _)
    rintro _ mid changed ⟨rfl,one⟩
    apply compose (b := (7,bytes (fixedDecl κ))) tick keeps
      (right (n+1) (one.advance beginAt arg)) rfl
    rintro _ last ready ⟨rfl,two⟩
    have saved := (two.kept (firstSlot scope n + 1) (by unfold firstSlot; omega)).trans one.held
    apply invoke extras (ref := ref) (i := i) (initial := out) (cell := cell i) (z := z i)
      tick pay beginAt.1 saved two.held two.range two.world two.agree
    intro after effect
    exact assigned two.range (fun j lt => (two.kept j (by unfold firstSlot at lt ⊢; omega)).trans (one.kept j lt))
      ⟨_,_,one.effects,two.effects,effect⟩ effect.world effect.agree


namespace Admitted
variable (h : Admitted ctx run)

def symbol (_h : Admitted ctx run) := writerId scope
def definition (_h : Admitted ctx run) := implementation (fixedDecl κ)
def image := functionImage h.definition h.symbol Pointer.callLayouts

def startMemory :=
  (Genv.init_mem (Static.image h.image)).get
    (Option.isSome_iff_exists.mpr (function_initialized h.definition h.symbol Pointer.callLayouts))

def blocks (_i : I) : Blocks := frameBlock h.startMemory.nextblock

omit [Supports (storeFrameHistory (bytes (fixedDecl κ))) extras ctx.store] in
theorem fromImage (i : I) (xi : ExternalCalls) :
    ∃ le m, run.entry (h.blocks i) i xi (globalenv h.image) empty_env le m := by
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv (globalenv h.image).genv_genv) h.startMemory).mp (h.valid i)
  obtain ⟨le,ready⟩ := h.rootReady.ready i world
  exact ⟨le,m,function_resolves (fn := h.definition) rfl Pointer.callLayouts (PTree.gempty _ _),ready,agree⟩

variable (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok)
    (pay : KeepsCall ctx extras := by intro _ _ _ _ ok; exact ok)

def assign (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok)
    (pay : KeepsCall ctx extras := by intro _ _ _ _ ok; exact ok) :
    Certified ctx extras term
      (fun src code => src = term ∧ MapsSlot (symbols writer.toNat h.symbol) writer.toNat h.symbol ∧
        type_of_fundef (.Internal h.definition) = .Tfunction
          [ptrType (fixedDecl κ),intType κ] (intType κ) CompCert4Lean.Common.AST.cc_default ∧
        ctx.coversCall scope (site writer) (charges (fixedDecl κ)) ∧
        exprCalls src = List.replicate run.calls (site writer) ∧
        directCalls code = some (List.replicate run.calls h.symbol) ∧ code = run.emit 0)
      size (fun i => run.entry (ids i) i) (fun i => run.result (ids i) i 0) := by
  refine ⟨h.resources,_,cost run.budget,⟨rfl,named _ _,rfl,h.accounted,run.sites,run.dispatches _,rfl⟩,?_⟩
  intro i xi g f c e le m ready
  apply Total.weaken (run.execute extras 0 (tick _) keeps pay (h.inside i) ready)
  rintro _ _ ⟨⟨_,_,eq,out,_⟩,costs⟩
  exact ⟨⟨_,_,eq,out⟩,costs⟩

theorem covered : (h.assign extras size h.blocks tick keeps pay).Covered := by
  refine ⟨h.rootReady.domain,fun i => ?_⟩
  exact ⟨Main.noProviders,globalenv h.image,empty_env,h.fromImage i _⟩

def deliver
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok)
    (pay : KeepsCall ctx extras := by intro _ _ _ _ ok; exact ok) :=
  (h.covered extras size tick keeps pay).deliver

theorem occurrences :
    exprCalls term = List.replicate run.calls (site writer) ∧
    directCalls (h.deliver extras size tick keeps pay).val = some (List.replicate run.calls h.symbol) ∧
    directCalls h.definition.fn_body = some [] := ⟨run.sites,run.dispatches _,rfl⟩

/-- The assignment destinations on each actual execution are precisely
the source list, including both operands and the writer at every depth.
The first state prefixes the recorded successors for lvalue observation. -/
theorem implementsRecorded {ids i xi g e le m f c} (ready : run.entry ids i xi g e le m) :
    let s := state.State f (h.deliver extras size tick keeps pay).val c e le m
    Total xi g s fun xs t =>
      Actual xi g s xs t ∧
      (∀ js, Stores g (fixedDecl κ) (ids (ref i).id) ((E0,s)::xs) js ↔ js = run.destinations i) ∧
      (∃ last after, t = .State f .Sskip c e last after ∧ run.Outcome ids i 0 le m last after) ∧
      events xs = E0 ∧ Budget s xs t run.budget.1 run.budget.2 0 ∧ extras.Holds ctx.store (size i) s xs t := by
  intro s
  apply Total.weaken (Total.record (run.execute extras (f := f) (c := c) 0
    (tick (size i)) keeps pay (h.inside i) ready))
  rintro xs t ⟨path,⟨last,after,done,⟨silent,out⟩,log⟩,time,space,extra⟩
  exact ⟨path,fun js => ⟨fun other => other.unique log,fun eq => eq.symm ▸ log⟩,
    ⟨last,after,done,out⟩,silent,⟨time,space.space,space.exit⟩,extra⟩

/-- The delivered code works with every matching block map, including
objects allocated after any number of earlier global definitions. -/
theorem implements {ids i xi g e le m f c} (ready : run.entry ids i xi g e le m) :
    let s := state.State f (h.deliver extras size tick keeps pay).val c e le m
    Total xi g s fun xs t =>
      (∃ last after, t = .State f .Sskip c e last after ∧ run.Outcome ids i 0 le m last after) ∧
      events xs = E0 ∧ Budget s xs t run.budget.1 run.budget.2 0 ∧ extras.Holds ctx.store (size i) s xs t := by
  apply Total.weaken (h.implementsRecorded extras size tick keeps pay (f := f) (c := c) ready)
  exact fun _ _ h => h.2.2

end Admitted
end Evaluation
end WriteThrough
end Heap
end LeanC.Native
