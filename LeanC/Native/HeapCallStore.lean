import LeanC.Native.CallStore
import LeanC.Native.PointerConstruction

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r dst : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

namespace Heap

/-- A temporary callee frame can change the memory's next block.
Previously allocated generations keep their identities, permissions
and size headers, including the absence of access to retired ones. -/
theorem Realizes.unchanged {h : CHeap scalarTarget} {ids : Blocks} {m after : mem}
    (world : Realizes h ids m)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    Realizes h ids after where
  valid j lt := Mem.valid_block_unchanged_on _ _ _ _ same (world.valid j lt)
  distinct := world.distinct
  live j req found := by
    have old := world.live j req found
    refine ⟨old.fits,Mem.valid_block_unchanged_on _ _ _ _ same old.valid,?_,?_⟩
    · exact fun off k p => (same.unchanged_on_perm _ off k p old.valid old.valid).symm.trans
        (old.permission off k p)
    · exact Mem.load_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => old.valid) old.size
  retired j lt gone off k p perm := world.retired j lt gone off k p
    ((same.unchanged_on_perm _ off k p (world.valid j lt) (world.valid j lt)).mpr perm)

theorem Agrees.unchanged {h : CHeap scalarTarget} {ids : Blocks} {m after : mem} {contents : Contents}
    (agree : Agrees h contents ids m)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    Agrees h contents ids after := by
  intro _ _ ref i z known
  have init := agree ref i known
  refine ⟨init.range,Mem.load_unchanged_on _ _ _ _ _ _ _ same ?_ init.load⟩
  intro byte within
  exact Mem.perm_valid_block _ _ _ _ _ ((Mem.load_valid_access _ _ _ _ _ init.load).1 byte within)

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
end Heap
end LeanC.Native
