import LeanC.CallOffset
import LeanC.Native.HeapCallStore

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
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

namespace Heap.Pointer.CallOffset
open LeanC.Native.Aggregate
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
variable {d : ScalarDecl} {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {p : Pointer d ptr} {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩} {first prev pos : I → Nat}
    {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents} {z : I → Int}
    {value : I → d.Value} {rhs : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64}

variable (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]

/-- Run the call once and add the result to the pointer selected by
the original path. The continuation gets the exact location, permissions
and value of the computed pointer in the memory after the call. -/
private def atAddress (h : CallOffset ctx p ref first prev pos tree bindings x callee body)
    (ids : I → Blocks) {α : Type} [IsCType α] {op : Option (StoreRhs scope)}
    (src : CExpr (ScopedDraft scope) α) (resources : CExpr.ResourceProof ctx src op)
    (action : expr → statement) (syntaxOk : CExpr (ScopedDraft scope) α → (expr → statement) → Prop)
    (original : syntaxOk src action) (initial : I → mem → Prop)
    (stable : ∀ i m changed, initial i m →
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m changed → initial i changed)
    (post : I → temp_env → mem → Post)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits)
    (finish : ∀ i (xi : ExternalCalls) ge (fn : function) (cont : Clight.cont) e le m,
      Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) le m → initial i m →
      ∀ (code : statement) loc tests, tests ≤ p.testsBound →
        typeof loc = ptrType d →
        ExactValue ge e le m loc (ptrValue d (ids i (ref i).id) (pos i)) →
        Address (ids i) (ref i) (pos i) m →
        Silent xi ge tests (.State fn code cont e le m) (.State fn (action loc) cont e le m) →
        Executes (required extras) (withExtras (testedCosts p.testsBound) ctx.store) (size i)
          xi ge fn cont e le m code (post i le m)) :=
  (h.call.operand size extras (tempId (scope.length+1)) tick).thenUse src resources
    (fun index => p.emit (fun base => action (addCode d base index))) (testedCosts p.testsBound)
    (fun original use => syntaxOk original action ∧
      use = (fun index => p.emit (fun base => action (addCode d base index))) ∧
      ∀ i, ∃ tests, EvalIn ((bindings i).inScope scope) (len i).toNat (first i) p (prev i) tests ∧
        (prev i : Int) + y i = (pos i : Int) ∧ pos i ≤ (len i).toNat)
    ⟨original,rfl,fun i => ⟨_,(h.base.run i).choose_spec.inScope,h.step i,h.inside i⟩⟩
    (fun i _ _ _ le m => Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) le m ∧
      initial i m) y post tick limits (by
      rintro i xi ge fn cont e le m ⟨ready,init⟩ tr mid changed z result range raw eval cast
      obtain ⟨_,same,_,eq⟩ := h.call.observed size extras tick _ result
      refine ⟨eq,?_⟩
      have next := ready.unchanged same result.1.2.2.2.1
      have ev := (h.base.run i).choose_spec.inScope
      let index := expr.Etempvar (tempId scope.length) (intType r)
      obtain ⟨base,ty,exactPtr,steps⟩ := selected ev next.ints next.base
        (fun base => action (addCode d base index)) xi ge fn cont e changed
      have arg : ExactValue ge e mid changed index (intValue r (y i)) :=
        temp_exact _ result.1.2.2.2.2.2
      have ptr := shift_exact exactPtr ty arg rfl (body.evaluates i).range (h.step i)
      exact finish i xi ge fn cont e mid changed next (stable i _ _ init same)
        _ _ _ ev.bounds.2.2 rfl ptr (.ofBound next.world (h.inside i)) steps)

def assign (h : CallOffset ctx p ref first prev pos tree bindings x callee body) (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :=
  h.atAddress size extras ids (shifted (d := d) ptr callee a body) h.resources
    (.Sset (tempId scope.length))
    (fun src action => src = shifted (d := d) ptr callee a body ∧
      action = statement.Sset (tempId scope.length)) ⟨rfl,rfl⟩
    (fun _ _ => True) (by intros; trivial)
    (fun i le m tr last after =>
      let out := ptrValue d (ids i (ref i).id) (pos i)
      tr = E0 ∧ after = m ∧ last = PTree.set (tempId scope.length) out le ∧
      PTree.get (tempId scope.length) last = some out ∧
      Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) last after ∧
      Address (ids i) (ref i) (pos i) after)
    tick limits (by
      intro i xi ge fn cont e le m ready _ code loc tests bound _ ptr addr steps
      exact testedValue (ctx := ctx) (extras := extras)
        (Control.join steps (.next (ptr.step_set xi fn _ cont) rfl (.done _))) bound
        ⟨rfl,rfl,rfl,PTree.gss _ _ _, ready.keep (freshResult p _) _,addr⟩ _)


private theorem initialState (h : CallOffset ctx p ref first prev pos tree bindings x callee body)
    (i : I) {data : Contents} (valid : ValidContents (heap i) data) :
    ∃ ge le m, Resolves ge empty_env (tempId (scope.length+1)) (.Internal (fn body))
        [intType k] (intType r) ∧
      Ready p ((bindings i).inScope scope) (callBlocks scope body) (ref i) (first i) le m ∧
      Agrees (heap i) data (callBlocks scope body) m := by
  let id := tempId (scope.length+1)
  let g := globalenv (linked body id callLayouts)
  let start := IntegerCall.initial body id callLayouts
  obtain ⟨m,world,agree⟩ := (contents_iff (Genv.to_senv g.genv_genv) start).mp valid
  obtain ⟨le,ready⟩ := h.base.ready i world
  exact ⟨g,le,m,IntegerCall.resolves body callLayouts (PTree.gempty _ _),ready,agree⟩

theorem covered (h : CallOffset ctx p ref first prev pos tree bindings x callee body)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras (fun _ => callBlocks scope body) tick limits).Covered := by
  refine ⟨h.base.domain,?_⟩
  intro i
  obtain ⟨ge,le,m,link,ready,_⟩ := h.initialState i (data := fun _ _ => none) (ValidContents.empty (heap i))
  exact ⟨Main.noProviders,ge,empty_env,le,m,⟨link,ready.ints⟩,ready,trivial⟩

variable {h : CallOffset ctx p ref first prev (fun i => (cell i).val) tree bindings x callee body}

def Read.assign (s : h.Read contents z) (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :=
  h.atAddress size extras ids (member d ptr callee a body) s.resources
    (fun loc => .Sset (tempId scope.length) (loadCode d loc))
    (fun src action => src = member d ptr callee a body ∧
      action = fun loc => statement.Sset (tempId scope.length) (loadCode d loc))
    ⟨rfl,rfl⟩ (fun i m => Agrees (heap i) (contents i) (ids i) m)
    (fun _ _ _ agree same => agree.unchanged same)
    (fun i le m tr last after =>
      tr = E0 ∧ after = m ∧ last = PTree.set (tempId scope.length) (scalarDatum d.kind (z i)) le ∧
      (PTree.get (tempId scope.length) last).bind (readBack d.kind) = some (z i) ∧
      Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) last after ∧
      Address (ids i) (ref i) (cell i).val after ∧ (cell i).val < (len i).toNat)
    tick limits (by
      intro i xi ge fn cont e le m ready agree code loc tests bound _ ptr addr steps
      have init := agree (ref i) (cell i) (s.known i)
      have value := ready.world.read init ptr
      refine testedValue (ctx := ctx) (extras := extras)
        (Control.join steps (.next (value.step_set xi fn _ cont) rfl (.done _))) bound
        ⟨rfl,rfl,rfl,?_,ready.keep (freshResult p _) _,addr,(cell i).isLt⟩ _
      erw [PTree.gss,Option.bind_some]
      exact read_back init.range)

theorem Read.covered (s : h.Read contents z)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    (s.assign size extras (fun _ => callBlocks scope body) tick limits).Covered := by
  refine ⟨h.base.domain,?_⟩
  intro i
  obtain ⟨ge,le,m,link,ready,agree⟩ := h.initialState i (s.valid i)
  exact ⟨Main.noProviders,ge,empty_env,le,m,⟨link,ready.ints⟩,ready,agree⟩


variable [Supports (guardedStoreHistory p.testsBound) extras ctx.store]

def StoreAt.assign (s : h.StoreAt contents rhs) (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :=
  let right := certifyScalarExpr rhs.inScope
  h.atAddress size extras ids (member d ptr callee a body) s.resources
    (fun loc => .Sassign (loadCode d loc) right.val)
    (fun src action => src = member d ptr callee a body ∧
      ∃ arg, ScalarExprCorrect d rhs.term.expr (fun i => (bindings i).inScope scope) value arg ∧
        action = fun loc => statement.Sassign (loadCode d loc) arg)
    ⟨rfl,_,right.property,rfl⟩ (fun i m => Agrees (heap i) (contents i) (ids i) m)
    (fun _ _ _ agree same => agree.unchanged same)
    (fun i le m tr last after =>
      let datum := d.stored (value i)
      tr = E0 ∧ last = le ∧ ScalarResult d (d.observe (value i)) (scalarDatum d.kind datum) ∧
      Store (ids i) m (ref i) (cell i) datum after ∧
      Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) last after ∧
      Agrees (heap i) (write (contents i) (ref i) (cell i) datum) (ids i) after ∧
      Address (ids i) (ref i) (cell i).val after)
    tick limits (by
      intro i xi ge fn cont e le m ready agree code loc tests bound _ ptr addr steps
      obtain ⟨_,rep,eval⟩ := (right.property.evaluate i).result
      cases scalar_stored rep
      have range := d.stored_range (value i)
      have cast := scalar_cast d range m
      rw [← right.property.type_correct,scalar_unqualified] at cast
      obtain ⟨after,stored,world,updated⟩ := agree.initialize ready.world (ref i) (cell i) range
      have place := Static.deref_exact (scalarExprType d) ptr
      have step := assign_step place (layout_exact ge.genv_cenv d).2.2.2.1 (eval ready.ints ge e m)
        cast (by rw [addr.unsigned]; exact stored) xi fn cont (after := after)
      exact Executes.guardedStore (ctx := ctx) (extras := extras) steps bound stored step
        ⟨rfl,rfl,rep,stored,⟨world,ready.ints,ready.base⟩,updated,.ofBound world (h.inside i)⟩ _)

theorem StoreAt.covered (s : h.StoreAt contents rhs)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    (s.assign size extras (fun _ => callBlocks scope body) tick limits).Covered := by
  refine ⟨h.base.domain,?_⟩
  intro i
  obtain ⟨ge,le,m,link,ready,agree⟩ := h.initialState i (s.valid i)
  exact ⟨Main.noProviders,ge,empty_env,le,m,⟨link,ready.ints⟩,ready,agree⟩

/-- Recompute the displacement, including a fresh call, for the reload.
Require the source budget to account for both invocations. -/
def StoreAt.storeReload (s : h.StoreAt contents rhs) (checked : s.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked (s.assign size extras (fun _ => callBlocks scope body) tick limits)
    ((s.reload checked.second).assign size extras (fun _ => callBlocks scope body) tick limits)
    (s.covered size extras tick limits)
    (by
      rintro i xi ge e le m ⟨⟨link,_⟩,_⟩ _ _ _ ⟨_,_,_,_,_,_,_,_,_,_,ready,agree,_⟩
      exact ⟨⟨link,ready.ints⟩,ready,agree⟩)
    tick keeps

end Heap.Pointer.CallOffset
end LeanC.Native
