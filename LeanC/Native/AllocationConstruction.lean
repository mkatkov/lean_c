import LeanC.Native.StaticStorage
import LeanC.AllocationConstruction
import LeanC.Native.ResizeBranch
import LeanC.Native.PointerConstruction

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (cc_default)
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {env : I → IntegerBindings} {test count old : I → Int}
    {prev d : ScalarDecl} {reply : I → CAllocatorReply} {a b : IntegerDecl}
    {x : CheckedInteger (ScopedDraft scope) env a old}
    {y : CheckedInteger (ScopedDraft scope) env b count}
    {h h' : CHeap scalarTarget}
variable {base : CVarRef (ScopedDraft scope) (CPointerType prev.type)}
    {size : I → Nat} {capacity : Nat → Nat}

/-- The external symbols match the allocator harness. Result and copy
temporaries are outside the input slots, in the temporary namespace. -/
def allocatorSymbols : program :=
  ⟨[(tempId 3,.Gfun (.External .EF_malloc [intType .u64] voidPtr cc_default)),
    (tempId 4,.Gfun (.External .EF_free [voidPtr] .Tvoid cc_default))],
    [tempId 3,tempId 4],tempId 3,[],PTree.empty _,rfl⟩

abbrev allocatorGlobals := globalenv allocatorSymbols

private theorem linked :
    Linked allocatorGlobals empty_env (tempId 3) .EF_malloc [intType .u64] voidPtr ∧
    Linked allocatorGlobals empty_env (tempId 4) .EF_free [voidPtr] .Tvoid :=
  ⟨⟨rfl,tempId 0,rfl,rfl⟩,⟨rfl,tempId 1,rfl,rfl⟩⟩

private def restrictCount (y : CheckedInteger (ScopedDraft scope) env b count) :
    CheckedInteger (ScopedDraft scope) (fun i => (env i).inScope scope) b count :=
  ⟨y.term,fun i => (y.evaluates i).inScope⟩

abbrev resultId (scope : List Type) := tempId (scope.length+2)
abbrev copyId (scope : List Type) := tempId (scope.length+3)

theorem result_fresh (env : IntegerBindings) (scope : List Type) :
    Control.FreshFor (resultId scope) (env.inScope scope) := by
  intro j kind z found eq
  have lt := (IntegerBindings.inScope_slot found).1
  have same : j = scope.length+2 := tempId_injective eq
  omega

/-- Every prepared request delivers one statement for all inputs and
all matching memories. Only a grant needs the external symbol. -/
def PreparedFresh.deliver (q : PreparedFresh ctx p test d y reply size capacity)
    (rules : Rules ctx.rs) [SupportsPure rules ctx.store]
    [Supports (callHistory .EF_malloc) rules ctx.store] :
    {code : statement // ∀ (i : I) {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents}
    {m : mem} {ge : genv} {e : CompCert4Lean.Cfrontend.Clight.env} {le : temp_env}
    {xi : ExternalCalls} {fn : function} {k : cont},
      Realizes h ids m → Agrees h contents ids m →
      ∀ (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count i⟩ (reply i) h'),
      IntegerMatches ((env i).inScope scope) le →
      (test i ≠ 0 → Linked ge e (tempId 3) .EF_malloc [intType .u64] voidPtr) →
      Executes (required rules)
        (withExtras (branchBounds p (callCosts allocationCost) skipBounds)
          (branchExtras rules ctx.store ctx.store ctx.store))
        (offset d (count i).toNat) xi ge fn k e le m code
        (requested outcome ids contents m (resultId scope) le)} := by
  let arg := restrictCount y
  refine ⟨requestCode p (resultId scope) (tempId 3) d (certifyInteger arg).val,?_⟩
  intro i h h' ids contents m ge e le xi fn k world agree outcome init link
  obtain ⟨_,run⟩ := q.decision.run i
  have correct := (certifyInteger arg).property
  obtain ⟨range,_,val⟩ := correct.evaluate i
  exact request_statement (ctx := ctx) (extras := rules)
    (a := (certifyInteger arg).val) (src := b.kind) world agree outcome run.inScope init
    (q.decision.agrees i outcome) (fun on => ⟨link on,correct.type_correct,range,val init ge e m⟩)


/-- Resize includes the old and new sizes, the copy and the release.
The source guard is also the guard of the emitted statement. -/
def PreparedResize.deliver (q : PreparedResize ctx p test base x d y reply size capacity)
    (rules : Rules ctx.rs) [SupportsPure rules ctx.store]
    [Supports (callHistory .EF_malloc) rules ctx.store]
    [Supports Copy.history rules ctx.store] [Supports (callHistory .EF_free) rules ctx.store]
    (tick : ∀ n, Tick (required rules) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    {code : statement // ∀ (i : I) {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents}
    {m : mem} {ge : genv} {e : CompCert4Lean.Cfrontend.Clight.env} {le : temp_env}
    {xi : ExternalCalls} {fn : function} {k : cont}
      (original : CDynamicMemoryBlock h ⟨prev,old i⟩),
      Realizes h ids m → Agrees h contents ids m →
      ∀ (outcome : CAllocationResult (.resize original) ⟨d,count i⟩ (reply i) h'),
      IntegerMatches ((env i).inScope scope) le →
      (test i ≠ 0 →
        Linked ge e (tempId 3) .EF_malloc [intType .u64] voidPtr ∧
        Linked ge e (tempId 4) .EF_free [voidPtr] .Tvoid ∧
        PTree.get (tempId base.toNat) le = some (.Vptr (ids original.id) Ptrofs.zero)) →
      Executes (required rules) (withExtras (branchBounds p Resize.bounds skipBounds)
        (branchExtras rules ctx.store (Resize.extra rules ctx.store ctx.store ctx.store ctx.store) ctx.store))
        (offset d (count i).toNat) xi ge fn k e le m code
        (Resize.requested outcome ids contents m (copyId scope) (resultId scope) le)} := by
  let fromArg := restrictCount x
  let toArg := restrictCount y
  refine ⟨branchCode p (Resize.code (tempId 3) (tempId 4) (copyId scope) (resultId scope)
    (tempId base.toNat) prev d (certifyInteger fromArg).val (certifyInteger toArg).val) .Sskip,?_⟩
  intro i h h' ids contents m ge e le xi fn k original world agree outcome init ready
  obtain ⟨_,run⟩ := q.decision.run i
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp base.declared
  have apart : base.toNat < scope.length := lt
  refine Resize.request (ctx := ctx) (extras := rules)
    (take := ctx.store) (move := ctx.store) (drop := ctx.store) i fromArg toArg original
    world agree outcome run.inScope init (q.decision.agrees i outcome) (result_fresh _ _)
    ?_ ?_ ?_ (fun on => ⟨init,ready on⟩) (tick _)
  all_goals
    intro eq
    have same := tempId_injective eq
    omega

def PreparedRelease.deliver (_q : PreparedRelease ctx base) (rules : Rules ctx.rs)
    [Supports (callHistory .EF_free) rules ctx.store] :
    {code : statement // ∀ {len : Int} {h : CHeap scalarTarget} {ids : Blocks} {contents : Contents}
    {m : mem} {ge : genv} {e : CompCert4Lean.Cfrontend.Clight.env} {le : temp_env}
    {xi : ExternalCalls} {fn : function} {k : cont}
      (ref : CDynamicMemoryBlock h ⟨prev,len⟩),
      Realizes h ids m → Agrees h contents ids m →
      Linked ge e (tempId 4) .EF_free [voidPtr] .Tvoid →
      PTree.get (tempId base.toNat) le = some (.Vptr (ids ref.id) Ptrofs.zero) →
      Executes (required rules) (withExtras (callCosts CResource.zero) ctx.store)
        (offset prev len.toNat) xi ge fn k e le m code (released ids contents m ref le)} := by
  refine ⟨freeCode (tempId 4) (pointer base),?_⟩
  intro len h ids contents m ge e le xi fn k ref world agree link ptr
  exact free_statement (ctx := ctx) (extras := rules) ref world agree link rfl (temp_exact _ ptr)


variable {contents : Contents}

/-- Install the two external symbols first. Heap blocks start beyond
the initialized globals, even if the source heap contains retired IDs. -/
theorem allocator_memory (ok : ValidContents h contents) :
    ∃ initial m, Genv.init_mem (Static.image allocatorSymbols) = some initial ∧
      Realizes h (frameBlock initial.nextblock) m ∧
      Agrees h contents (frameBlock initial.nextblock) m := by
  obtain ⟨initial,init⟩ := Static.init_exists allocatorSymbols (by
    intro id v found
    simp [Static.image,allocatorSymbols,CompCert4Lean.Cfrontend.Ctypes.program_of_program] at found
    rcases found with bad | bad <;> cases bad)
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv allocatorGlobals.genv_genv) initial).mp ok
  exact ⟨initial,m,init,world,agree⟩

theorem PreparedFresh.covered (_q : PreparedFresh ctx p test d y reply size capacity)
    (i : I) (ok : ValidContents h contents) :
    ∃ ids m, ∃ le : temp_env, Realizes h ids m ∧ Agrees h contents ids m ∧
      IntegerMatches ((env i).inScope scope) le ∧
      Linked allocatorGlobals empty_env (tempId 3) .EF_malloc [intType .u64] voidPtr := by
  obtain ⟨_,m,_,world,agree⟩ := allocator_memory ok
  exact ⟨_,m,_,world,agree,(env i).initialized scope,linked.1⟩

theorem PreparedResize.covered (q : PreparedResize ctx p test base x d y reply size capacity)
    (i : I) (original : CDynamicMemoryBlock h ⟨prev,old i⟩) (ok : ValidContents h contents) :
    ∃ ids m, ∃ le : temp_env, Realizes h ids m ∧ Agrees h contents ids m ∧
      IntegerMatches ((env i).inScope scope) le ∧
      Linked allocatorGlobals empty_env (tempId 3) .EF_malloc [intType .u64] voidPtr ∧
      Linked allocatorGlobals empty_env (tempId 4) .EF_free [voidPtr] .Tvoid ∧
      PTree.get (tempId base.toNat) le = some (.Vptr (ids original.id) Ptrofs.zero) := by
  obtain ⟨initial,m,_,world,agree⟩ := allocator_memory ok
  let v := CompCert4Lean.Common.Values.Vptr (frameBlock initial.nextblock original.id) Ptrofs.zero
  let ints := (env i).temps scope.length
  refine ⟨_,m,PTree.set (tempId base.toNat) v ints,world,agree,?_,linked.1,linked.2,PTree.gss _ _ _⟩
  intro j kind z found
  have apart : tempId j ≠ tempId base.toNat := by
    intro eq
    have some := (IntegerBindings.inScope_slot found).2
    rw [tempId_injective eq,q.separate] at some
    contradiction
  exact (PTree.gso v ints apart).trans ((env i).initialized scope _ _ _ found)

theorem PreparedRelease.covered (_q : PreparedRelease ctx base)
    {len : Int} (ref : CDynamicMemoryBlock h ⟨prev,len⟩) (ok : ValidContents h contents) :
    ∃ ids m, ∃ le : temp_env, Realizes h ids m ∧ Agrees h contents ids m ∧
      Linked allocatorGlobals empty_env (tempId 4) .EF_free [voidPtr] .Tvoid ∧
      PTree.get (tempId base.toNat) le = some (.Vptr (ids ref.id) Ptrofs.zero) := by
  obtain ⟨_,m,_,world,agree⟩ := allocator_memory ok
  exact ⟨_,m,PTree.set (tempId base.toNat) _ (PTree.empty _),world,agree,linked.2,PTree.gss _ _ _⟩

end LeanC.Native.Heap
