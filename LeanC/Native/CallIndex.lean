import LeanC.Native.StaticConstruction
import LeanC.Native.CertifiedCall
import LeanC.CallIndex
import LeanC.Native.ArrayConstruction
import LeanC.Native.EffectfulIndex
import LeanC.Native.CallFrame

namespace LeanC.Native.Aggregate.ArrayAccess.PreparedCall
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall
open LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S : Type} [IsCType S] {d : ScalarDecl} {n : Nat}
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {values : I → Fin n → Option Int} {value : I → Int}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y} {index : I → Fin n}
    {access : ArrayAccess d base source path u' tag v ds}

def assign (h : access.PreparedCall ctx values tree bindings x callee body index value)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  certifyArrayAfterIn access.lower.property
    (h.call.operand size extras (tempId (scope.length+1)) tick) h.resources (tempId scope.length)
    (fun i _ m tr mid after j z => tr = E0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
      IntegerMatches ((bindings i).inScope scope) mid ∧ j = index i ∧ z = value i)
    (fun _ => tick _) access.small access.selected

variable (h : access.PreparedCall ctx values tree bindings x callee body index value)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]

/-- The caller establishes the selected cell in its initial memory. The
callee proof transports that fact to the actual memory of the load. -/
theorem ready (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i : I} {g e le m} (xi : ExternalCalls)
    (link : Resolves g e (tempId (scope.length+1)) (.Internal (fn body)) [intType k] (intType r))
    (matched : IntegerMatches ((bindings i).inScope scope) le)
    (init : ArrayEntry base.toNat (root u' tag v ds) access.lower.val.1 access.lower.val.2.2
      d (index i) (value i) g e m) :
    (h.assign size extras tick).entry i xi g e le m := by
  refine ⟨⟨link,matched⟩,?_⟩
  intro tr mid after z run
  obtain ⟨silent,same,kept,result⟩ := h.call.observed size extras tick _ run
  exact ⟨index i,result.trans (h.selected i),value i,⟨silent,same,kept,rfl,rfl⟩,init.unchanged same⟩

theorem covered (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) : (h.assign size extras tick).Covered := by
  obtain ⟨e,m,alloc,link⟩ := access.callFrame body
  refine ⟨h.read.domain,?_⟩
  intro i
  obtain ⟨next,_,_,_,_,cells⟩ := access.initializedIn rfl alloc _ (h.read.valid i)
  exact ⟨Main.noProviders,_,e,_,next,h.ready size extras tick _ link
    ((bindings i).initialized scope) (cells _ _ (h.read.selected i))⟩

end LeanC.Native.Aggregate.ArrayAccess.PreparedCall

namespace LeanC.Native.Static.Copy
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit} {observe : Contents lit → Int}

namespace Prepared
variable {body : Returning lit update observe} {callee : Callee scope}
    {values : I → Contents lit} {index : I → Fin lit.source.count}
    (h : Prepared body callee values index ctx)
variable (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)

def invoke (h : Prepared body callee values index ctx) :=
  let id := poolId scope.length 1
  let table := poolId scope.length 0
  certifyNullaryIn ctx extras size (IntegerCall.symbols callee.toNat id)
    (CFunc.withSteps.{0} body h.admitted) id (tempId scope.length) callee rfl h.invocation
    (.Internal (fn h.admitted table)) (IntegerCall.named _ _) rfl
    (bodyCost body standard oneStepCosts) (bodyCost body extras ctx.store)
    (fun i _ ge m => Initialized ge table lit.source m b (values i))
    (fun i => outcome body (values i) b) (fun _ => tick _)
    (fun _ xi _ _ init => returns (ctx := ctx) h.admitted extras (tick _) init xi)
    (by rintro i _ _ _ _ ⟨_,_,eq⟩; exact ⟨_,result_range body (values i),eq⟩)

def operand (h : Prepared body callee values index ctx) :=
  Argument.scalar (d := .integer (.fixed .s32)) (ctx := ctx) (extras := extras) (size := size)
    (extra := (invocationContext ctx extras (bodyCost body extras ctx.store)).store)
    (tempId scope.length) (h.invoke size extras b tick)
    (by rintro _ _ _ _ _ _ ⟨z,range,_,rfl⟩; exact ⟨z,range,PTree.gss _ _ _⟩)

def assign (h : Prepared body callee values index ctx)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
      by exact standard_tick) :=
  certifyStaticAfterIn (lit.expr (ScopedDraft scope)) lit (h.operand size extras b tick)
    (poolId scope.length 0) (tempId scope.length) (fun _ => tick _) (resolve_original lit _)
    h.resources (fun i _ m tr _ after j z =>
      tr = E0 ∧ written body.action (values i) b m after ∧ j = index i ∧
      z = result body values index i)

/-- The callee and the consumer see the same block. No preservation
assumption is made about the contents at the selected position. -/
theorem ready {i : I} {ge e le m} (xi : ExternalCalls)
    (link : Resolves ge e (poolId scope.length 1)
      (.Internal (fn h.admitted (poolId scope.length 0))) [] (intType .s32))
    (visible : PTree.get (poolId scope.length 0) e = none)
    (init : Initialized ge (poolId scope.length 0) lit.source m b (values i)) :
    (h.assign size extras b tick).entry i xi ge e le m := by
  refine ⟨⟨link,init⟩,?_⟩
  rintro tr mid after z ⟨⟨x,_,⟨silent,write,eq⟩,rfl⟩,range,held⟩
  rw [h.selected i] at eq
  have ok : HoldsInt (PTree.set (tempId scope.length) (intValue .s32 x) le)
      (tempId scope.length) .s32 (index i).val :=
    ⟨h.indexRange i,(PTree.gss _ _ _).trans (congrArg some eq)⟩
  have next := contents_after body.action h.admitted.writable init write
  exact ⟨index i,(ok.unique (y := z) ⟨range,held⟩).symm,b,_,next,visible,silent,write,rfl,rfl⟩

theorem covered (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) : (h.assign size extras (tempId 0) tick).Covered := by
  obtain ⟨⟨m,_,live⟩,link⟩ := initialized scope.length h.admitted
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨next,ready⟩ := live.fill h.admitted.writable (values i) (h.valid i)
  exact ⟨Main.noProviders,_,empty_env,PTree.empty _,next,
    h.ready size extras _ tick _ link (PTree.gempty _ _) ready⟩

theorem bounds :
    (h.assign size extras b tick).bounds =
      Resource.costs ⟨fun _ => 3 * writes body.action + 7⟩ CResource.zero CResource.zero := by
  change sequenceCost standard oneStepCosts
    (invocationCost standard oneStepCosts (bodyCost body standard oneStepCosts)) oneStepCosts = _
  rw [body_standard]
  have eq : 1 + (1 + (3 * writes body.action + 2 + 1) + (1 + 1)) =
      3 * writes body.action + 7 := by omega
  exact congrArg (fun n => Resource.costs ⟨fun _ => n⟩ CResource.zero CResource.zero) eq

/-- The source result and the complete table after execution, for every
matching entry state. The existing global is reused, with no fresh bytes. -/
theorem implements {i : I} {ge e m} (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env)
    (link : Resolves ge e (poolId scope.length 1)
      (.Internal (fn h.admitted (poolId scope.length 0))) [] (intType .s32))
    (visible : PTree.get (poolId scope.length 0) e = none)
    (init : Initialized ge (poolId scope.length 0) lit.source m b (values i)) :
    let op := h.assign size extras b tick
    let start := state.State f op.code c e le m
    Total xi ge start fun xs last =>
      let z := result body values index i
      let out := PTree.set (tempId scope.length) (intValue lit.source.element.kind z) le
      (∃ after, last = .State f .Sskip c e out after ∧ written body.action (values i) b m after ∧
        Initialized ge (poolId scope.length 0) lit.source after b (update (values i))) ∧
      HoldsInt out (tempId scope.length) lit.source.element.kind z ∧ events xs = E0 ∧
      Budget start xs last (3 * writes body.action + 7) 0 0 ∧
      extras.Holds (Index.context (h.operand size extras b tick)).store (size i) start xs last := by
  intro op start
  apply Total.weaken (op.guarantees i xi ge f c e le m (h.ready size extras b tick xi link visible init))
  rintro xs last ⟨⟨_,after,done,_,_,_,⟨⟨_,_,_,rfl⟩,_,_⟩,⟨silent,write,rfl,rfl⟩,range,rfl,_⟩,budget,more⟩
  have next := contents_after body.action h.admitted.writable init write
  unfold Certified.steps Certified.space at budget
  rw [show op.bounds = _ from h.bounds size extras b tick] at budget
  erw [PTree.set2] at done
  exact ⟨⟨_,done,write,next⟩,⟨range,PTree.gss _ _ _⟩,silent,budget,more⟩

end Prepared
end LeanC.Native.Static.Copy
