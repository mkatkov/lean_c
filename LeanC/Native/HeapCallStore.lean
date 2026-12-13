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

/-- A callee preserves both the pointer variable and the integer inputs
to all of its displacement tests. -/
theorem Ready.unchanged {d : ScalarDecl}
    {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)} {p : Pointer d ptr}
    {h : CHeap scalarTarget} {len : Int} {ref : CDynamicMemoryBlock h ⟨d,len⟩}
    {b : IntegerBindings} {ids : Blocks} {start le m mid after}
    (ready : Ready p (b.inScope scope) ids ref start le m)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after)
    (kept : ∀ other, other ≠ tempId scope.length → PTree.get other mid = PTree.get other le) :
    Ready p (b.inScope scope) ids ref start mid after where
  world := ready.world.unchanged same
  ints j t z found := (kept _ (b.fresh scope j t z found)).trans (ready.ints j t z found)
  base := atRoot_map₂ ready.base (freshResult p b).1 (fun _ h ne => (kept _ ne).trans h)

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
def assign (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok) :=
  (h.call.asRhs size extras dst tick).thenUse (.deref dest) h.store.resources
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
      obtain ⟨_,same,_,kept,rfl⟩ := h.call.assigned size extras tick result
      have ev := (h.store.defined.run i).choose_spec.inScope
      let target : Destination (.integer (.fixed dst)) :=
        ⟨heap i,len i,out i,element i,contents i,ids i⟩
      obtain ⟨after,_,stored,valid,updated,_,_,steps,step⟩ :=
        Pointer.assign (dest := target) (z := convertInt dst (y i)) ev
          (ready.unchanged same kept) (agree.unchanged same) range held cast xi fn cont
      exact ⟨rfl,Executes.guardedStore (ctx := ctx) (extras := extras) steps ev.bounds.2.2 stored step
        ⟨rfl,rfl,stored,valid,updated,(h.store.written i (convert_range dst (y i))).2⟩ _⟩)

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

end PreparedCallStore
end Pointer
end Heap
end LeanC.Native
