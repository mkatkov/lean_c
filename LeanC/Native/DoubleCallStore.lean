import LeanC.DoubleCallStore
import LeanC.Native.IntegerPair
import LeanC.Native.CallOffset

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

namespace Heap.Pointer.CallOffset.StoreCall
open LeanC.Native.Aggregate
variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {bindings : I → IntegerBindings} {sz sz' : CIntSize} {sg sg' : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {l : Control a} {t : Control b} {k r j s dst : IntKind}
    {x y w v : I → Int} {f : IntegerCall.Callee scope k r} {g : IntegerCall.Callee scope j s} {left : Body k r x y} {right : Body j s w v}
    {one : IntegerCall.Prepared ctx l bindings x f left}
    {ptr : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {p : Pointer (.integer (.fixed dst)) ptr} {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩}
    {first prev : I → Nat} {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents}
    {h : CallOffset ctx p ref first prev (fun i => (cell i).val) t bindings w g right}

def blocks (store : h.StoreCall contents one) : Blocks :=
  frameBlock (store.pair.initial callLayouts).nextblock

variable (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports (frameHistory (bytes j)) extras ctx.store]
    [Supports (guardedStoreHistory p.testsBound) extras ctx.store]

/-- The value call runs first, the displacement call second. Both are
silent, release their frames, and preserve the underlying pointer path.
Clight performs the final integer conversion in the assignment. -/
def assign (store : h.StoreCall contents one) (ids : I → Blocks)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : store.pair.KeepsLimits size extras tick := by intro _ _ _ _ ok; exact ok) :=
  let d := ScalarDecl.integer (.fixed dst)
  store.pair.thenUse size extras (member d ptr g b right) store.resources
    (fun arg index => p.emit (fun base => .Sassign (loadCode d (addCode d base index)) arg))
    (testedCosts p.testsBound)
    (fun src use => src = member d ptr g b right ∧
      use = (fun arg index => p.emit (fun base => .Sassign (loadCode d (addCode d base index)) arg)) ∧
      ∀ i, ∃ tests, EvalIn ((bindings i).inScope scope) (len i).toNat (first i) p (prev i) tests ∧
        (prev i : Int) + v i = ((cell i).val : Int) ∧ (cell i).val < (len i).toNat)
    ⟨rfl,rfl,fun i => ⟨_,(h.base.run i).choose_spec.inScope,h.step i,(cell i).isLt⟩⟩
    (fun i _ _ _ le m => Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) le m ∧
      Agrees (heap i) (contents i) (ids i) m)
    (fun i le m tr last after =>
      let datum := convertInt dst (y i)
      tr = E0 ∧ last = le ∧ Store (ids i) m (ref i) (cell i) datum after ∧
      Ready p ((bindings i).inScope scope) (ids i) (ref i) (first i) last after ∧
      Agrees (heap i) (write (contents i) (ref i) (cell i) datum) (ids i) after ∧
      Address (ids i) (ref i) (cell i).val after)
    tick limits (by
      rintro i xi ge fn cont e le m ⟨ready,agree⟩ tr mid changed ⟨_,same,ints,kept,arg,index⟩
      have world := ready.world.unchanged same
      have root : p.atRoot ((bindings i).inScope scope) (fun r =>
          PTree.get (tempId r.toNat) mid = some (ptrValue d (ids i (ref i).id) (first i))) :=
        atRoot_map₂ ready.base (atRoot_all fun r => (List.getElem?_eq_some_iff.mp r.declared).1)
          (fun _ h lt => (kept _ lt).trans h)
      have ev := (h.base.run i).choose_spec.inScope
      let use := fun base => statement.Sassign
        (loadCode d (addCode d base (.Etempvar (tempId scope.length) (intType s))))
        (.Etempvar (tempId (scope.length+3)) (intType r))
      obtain ⟨base,ty,exactPtr,steps⟩ := selected ev ints root use xi ge fn cont e changed
      have ptr := shift_exact exactPtr ty (temp_exact (intType s) index.2) rfl index.1 (h.step i)
      have addr := Address.ofBound world (ref := ref i) (h.inside i)
      obtain ⟨after,stored,valid,updated⟩ := Agrees.initialize (agree.unchanged same) world (ref i) (cell i)
        (convert_range dst (y i))
      have place := Static.deref_exact (scalarExprType d) ptr
      have step := assign_step place (layout_exact ge.genv_cenv d).2.2.2.1 (temp_exact (intType r) arg.2)
        (int_cast r dst arg.1 changed) (by rw [addr.unsigned]; exact stored) xi fn cont (after := after)
      exact Executes.guardedStore (ctx := ctx) (extras := extras) steps ev.bounds.2.2 stored step
        ⟨rfl,rfl,stored,⟨valid,ints,root⟩,updated,.ofBound valid (h.inside i)⟩ _)


theorem covered (store : h.StoreCall contents one)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : store.pair.KeepsLimits size extras tick := by intro _ _ _ _ ok; exact ok) :
    (store.assign size extras (fun _ => store.blocks) tick limits).Covered := by
  refine ⟨h.base.domain,?_⟩
  intro i
  let ge := globalenv (store.pair.linked callLayouts)
  let start := store.pair.initial callLayouts
  obtain ⟨m,world,agree⟩ := (contents_iff (Genv.to_senv ge.genv_genv) start).mp (store.valid i)
  obtain ⟨le,ready⟩ := h.base.ready i world
  exact ⟨Main.noProviders,ge,empty_env,le,m,store.pair.resolves callLayouts,ready.ints,ready,agree⟩

/-- The reload reuses the displacement symbol in the linked image and
evaluates that call again, with the memory left by the assignment. -/
def storeReload (store : h.StoreCall contents one) (checked : store.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : store.pair.KeepsLimits size extras tick := by intro _ _ _ _ ok; exact ok)
    (readLimits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked (store.assign size extras (fun _ => store.blocks) tick limits)
    ((store.reload checked.second).assign size extras (fun _ => store.blocks) tick readLimits)
    (store.covered size extras tick limits)
    (by
      rintro i xi ge e le m ⟨links,_⟩ _ _ _ ⟨_,_,_,_,_,_,_,_,_,ready,agree,_⟩
      exact ⟨⟨links.2,ready.ints⟩,ready,agree⟩)
    tick keeps

end Heap.Pointer.CallOffset.StoreCall
end LeanC.Native
