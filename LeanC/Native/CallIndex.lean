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

/-- The callee can feed different consumers. Its contract uses the table
on entry and returns a value observed after the actual stores. -/
def invokeAt (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {body : Returning lit update observe} {callee : Callee scope}
    (values : I → Contents lit) (admitted : Admitted body ctx.requiresCost)
    (permit : CExpr.ResourceProof ctx (call body admitted callee) ∧
      (CFunc.withSteps.{0} body admitted).Accounted ctx callee.toNat)
    (table id dst : ident) {symbols : Nat → Option ident}
    (mapped : MapsSlot symbols callee.toNat id) :=
  certifyNullaryIn ctx extras size symbols
    (CFunc.withSteps.{0} body admitted) id dst callee rfl permit.1 permit.2
    (.Internal (fn admitted table)) mapped rfl
    (bodyCost body standard oneStepCosts) (bodyCost body extras ctx.store)
    (fun i _ ge m => Initialized ge table lit.source m b (values i))
    (fun i => outcome body (values i) b) (fun _ => tick _)
    (fun _ xi _ _ init => returns (ctx := ctx) admitted extras (tick _) init xi)
    (by rintro i _ _ _ _ ⟨_,_,eq⟩; exact ⟨_,result_range body (values i),eq⟩)

namespace Prepared
variable {body : Returning lit update observe} {callee : Callee scope}
    {values : I → Contents lit} {index : I → Fin lit.source.count}
    (h : Prepared body callee values index ctx)
variable (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)

def invoke (h : Prepared body callee values index ctx) :=
  invokeAt size extras b tick values h.admitted ⟨h.invocation,h.accounted⟩
    (poolId scope.length 0) (poolId scope.length 1) (tempId scope.length) (IntegerCall.named _ _)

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

open LeanC.Native.IntegerCall LeanC.Native.Parameters

variable (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {body : Returning lit update observe} {callee : Copy.Callee scope}
    (admitted : Admitted body ctx.requiresCost)
    (permit : CExpr.ResourceProof ctx (call body admitted callee) ∧
      (CFunc.withSteps.{0} body admitted).Accounted ctx callee.toNat)
    {table id : ident} {symbols : Nat → Option ident}
    (mapped : MapsSlot symbols callee.toNat id)

/-- Each argument gets a separate temporary. The existing call proof
runs on the state left by its predecessors and supplies the conversion. -/
def arguments (table : ident) (mapped : MapsSlot symbols callee.toNat id) :
    (ks : List IntKind) → (I → Contents lit) → Nat → Arguments ctx extras size (parameters ks)
  | [], _, _ => .nil
  | k :: ks, vs, start =>
    .cons (Argument.integer (ctx := ctx)
      (extra := (invocationContext ctx extras (bodyCost body extras ctx.store)).store)
      k (tempId start) (invokeAt size extras b tick vs admitted permit table id (tempId start) mapped)
      (returned.delivers _ _ _))
      (arguments table mapped ks (fun i => update (vs i)) (start+1))

theorem argument_terms (table : ident) (ks : List IntKind) (vs : I → Contents lit) (start : Nat) :
    (arguments size extras b tick admitted permit table mapped ks vs start).terms =
      actualTerms (call body admitted callee) ks := by
  induction ks generalizing vs start with
  | nil => funext i; exact Fin.elim0 i
  | cons k ks ih =>
    funext i
    cases i using Fin.cases with
    | zero => rfl
    | succ j => exact congrFun (ih (fun i => update (vs i)) (start+1)) j

theorem argument_types (table : ident) (ks : List IntKind) (vs : I → Contents lit) (start : Nat) :
    (arguments size extras b tick admitted permit table mapped ks vs start).types = ks.map intType := by
  induction ks generalizing vs start with
  | nil => rfl
  | cons k ks ih => exact congrArg (List.cons (intType k)) (ih (fun i => update (vs i)) (start+1))

/-- Keep every intermediate memory. Each subproof records the exact
stores of one call starting at the preceding result. -/
def writesFor (body : Returning lit update observe) (b : block) :
    List IntKind → Contents lit → mem → mem → Prop
  | [], _, m, last => last = m
  | _ :: ks, s, m, last => ∃ next, written body.action s b m next ∧
      writesFor body b ks (update s) next last

theorem writesFor.initialized {ks : List IntKind} {s : Contents lit} {m last : mem} {g table b}
    (run : writesFor body b ks s m last) (writable : lit.source.form ≠ .stringStorage)
    (init : Initialized g table lit.source m b s) :
    Initialized g table lit.source last b (afterCalls body ks s) := by
  induction ks generalizing s m with
  | nil => cases run; exact init
  | cons k ks ih =>
    obtain ⟨_,first,rest⟩ := run
    exact ih rest (contents_after body.action writable init first)

/-- The arity determines exactly how often the producer runs. The first
argument consumes the initial table, the last one sees every earlier write. -/
theorem argument_results {ks : List IntKind} {vs : I → Contents lit} {start : Nat}
    {i le m tr last after vals}
    (run : (arguments size extras b tick admitted permit table mapped ks vs start).Eval
      i le m tr last after vals) :
    tr = E0 ∧ writesFor body b ks (vs i) m after ∧
    (∀ j, vals = actuals (bindingsFor (actualValues body ks (vs i)) j)) ∧
    ∀ j, j < start → PTree.get (tempId j) last = PTree.get (tempId j) le := by
  induction ks generalizing vs start le m tr vals with
  | nil =>
    obtain ⟨rfl,rfl,rfl,rfl⟩ := run
    exact ⟨rfl,rfl,fun _ => rfl,fun _ _ => rfl⟩
  | cons k ks ih =>
    obtain ⟨first,mid,next,x,rest,tail,⟨⟨u,ru,⟨rfl,write,eq⟩,rfl⟩,v,hv,rfl⟩,
      eval,_,rfl,rfl⟩ := run
    have computed := hv.unique (y := (body.run (vs i)).2)
      ⟨result_range body (vs i),(PTree.gss _ _ _).trans (congrArg some eq)⟩
    subst v
    obtain ⟨rfl,restRun,converted,kept⟩ :=
      ih (vs := fun j => update (vs j)) (start := start+1) eval
    refine ⟨rfl,⟨next,write,restRun⟩,?_,?_⟩
    · intro j
      rw [converted (j+1)]
      rfl
    · intro j before
      exact (kept j (Nat.lt_succ_of_lt before)).trans
        (PTree.gso _ _ (fun h => (Nat.ne_of_lt before) (tempId_injective h)))

theorem argument_entry (ks : List IntKind) (vs : I → Contents lit) (start : Nat)
    {i xi g e le m}
    (link : Resolves g e id (.Internal (fn admitted table)) [] (intType .s32))
    (init : Initialized g table lit.source m b (vs i)) :
    (arguments size extras b tick admitted permit table mapped ks vs start).Ready i xi g e le m := by
  induction ks generalizing vs start le m with
  | nil => exact trivial
  | cons k ks ih =>
    refine ⟨⟨link,init⟩,?_⟩
    rintro first mid next _ ⟨⟨_,_,⟨_,write,_⟩,_⟩,_⟩
    refine ⟨ih (fun j => update (vs j)) (start+1) (contents_after body.action admitted.writable init write),?_⟩
    intro rest last after vals ev
    exact (argument_results size extras b tick admitted permit mapped
      (ks := ks) (vs := fun j => update (vs j)) (start := start+1) ev).2.2.2 start (Nat.lt_succ_self _)

theorem argument_bounds (ks : List IntKind) (vs : I → Contents lit) (start time peak : Nat) :
    (arguments size extras b tick admitted permit table mapped ks vs start).bounds
        (Resource.costs ⟨fun _ => time⟩ ⟨fun _ => peak⟩ CResource.zero) =
      Resource.costs ⟨fun _ => ks.length * (3 * writes body.action + 6) + time⟩
        ⟨fun _ => peak⟩ CResource.zero := by
  induction ks generalizing vs start with
  | nil => rw [List.length_nil,Nat.zero_mul,Nat.zero_add]; rfl
  | cons k ks ih =>
    change sequenceCost standard oneStepCosts
      (invocationCost standard oneStepCosts (bodyCost body standard oneStepCosts))
      ((arguments size extras b tick admitted permit table mapped ks (fun i => update (vs i))
        (start+1)).bounds _) = _
    rw [ih,body_standard]
    have eq : 1 + (1 + (3 * writes body.action + 2 + 1) +
        (1 + (ks.length * (3 * writes body.action + 6) + time))) =
        (k :: ks).length * (3 * writes body.action + 6) + time := by
      rw [List.length_cons,Nat.succ_mul ks.length]
      omega
    change Resource.costs ⟨fun _ => 1 + (1 + (3 * writes body.action + 2 + 1) +
        (1 + (ks.length * (3 * writes body.action + 6) + time)))⟩
      ⟨fun _ => max 0 (0 + max 0 (0 + max 0 (0 + peak)))⟩ CResource.zero = _
    simp only [eq,Nat.zero_add,Nat.zero_max]

namespace Applied
variable {ks : List IntKind} {vs : I → Contents lit} {d : ScalarDecl} {out : I → d.Value}
    {consumer : ScalarBodyFor ks d (fun i => actualValues body ks (vs i)) out}
    {ref : CVarRef (ScopedDraft scope) (CFunctionType (parameters ks) false d.type)}
    (h : Applied body callee vs consumer ref ctx)

/-- The same source slots map to the same two functions throughout the
argument list. All symbols follow both the caller slots and argument slots. -/
theorem names (h : Applied body callee vs consumer ref ctx) :
    let slots := scope.length + ks.length
    let symbols := pairedSymbols callee.toNat ref.toNat (poolId slots 1) (poolId slots 2)
    MapsSlot symbols callee.toNat (poolId slots 1) ∧ MapsSlot symbols ref.toNat (poolId slots 2) :=
  paired ⟨fun eq => (h.distinct eq).elim,fun eq => (by
    have bad : 1 = 2 := poolId_injective eq
    contradiction)⟩

def operands (h : Applied body callee vs consumer ref ctx) :=
  arguments size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ (poolId (scope.length + ks.length) 0)
    h.names.1 ks vs (scope.length+1)

variable [Supports (frameHistory (parameterBytes ks)) extras ctx.store]

def assign (h : Applied body callee vs consumer ref ctx) :=
  scalarCall (ctx := ctx) size extras consumer h.ready ref h.resources h.consumerAccounted
    (h.operands size extras b tick) Eq (poolId (scope.length + ks.length) 2) (tempId scope.length)
    h.names.2 (fun _ => tick _)
    (congrArg ((scalarDefinition consumer h.ready).invoke ref rfl)
      (argument_terms size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1 _ _ _ _))
    (argument_types size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1 _ _ _ _)

def Links (h : Applied body callee vs consumer ref ctx) (ge : genv) (e : env) :=
  let slots := scope.length + ks.length
  Resolves ge e (poolId slots 1) (.Internal (fn h.admitted (poolId slots 0))) [] (intType .s32) ∧
  Resolves ge e (poolId slots 2) (.Internal (deliverScalar consumer h.ready).val)
    (ks.map intType) (scalarExprType d)

theorem entry {i xi ge e le m} (links : h.Links ge e)
    (init : Initialized ge (poolId (scope.length + ks.length) 0) lit.source m b (vs i)) :
    (h.assign size extras b tick).entry i xi ge e le m := by
  have ty : (h.operands size extras b tick).types = ks.map intType :=
    argument_types size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1 _ _ _ _
  refine ⟨?_,argument_entry size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1 ks vs _ links.1 init,?_⟩
  · rw [ty]
    exact links.2
  intro tr last after vals run
  exact ⟨i,rfl,(argument_results size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1
    (ks := ks) (vs := vs) (start := scope.length+1) run).2.2.1 0⟩

/-- Extend the producer's image with the exact function delivered for
the consumer. The table definition is shared by all argument uses. -/
def linked (h : Applied body callee vs consumer ref ctx) : program :=
  let slots := scope.length + ks.length
  let p := Copy.linked slots h.admitted
  {p with prog_defs := p.prog_defs.concat (poolId slots 2,.Gfun (.Internal (deliverScalar consumer h.ready).val))}

theorem initialized (h : Applied body callee vs consumer ref ctx) :
    let slots := scope.length + ks.length
    let ge := globalenv h.linked
    (∃ m, Genv.init_mem (image h.linked) = some m ∧
      Initialized ge (poolId slots 0) lit.source m (tempId 0)) ∧ h.Links ge empty_env := by
  intro slots ge
  let table := PTree.set (poolId slots 0) (tempId 0) (PTree.empty ident)
  let both := PTree.set (poolId slots 1) (tempId 1) table
  have a : poolId slots 0 ≠ poolId slots 1 := fun eq => Nat.zero_ne_one (poolId_injective eq)
  have b : poolId slots 0 ≠ poolId slots 2 := fun eq => (by decide : 0 ≠ 2) (poolId_injective eq)
  have c : poolId slots 1 ≠ poolId slots 2 := fun eq => (by decide : 1 ≠ 2) (poolId_injective eq)
  have signature := ((deliverScalar consumer h.ready).property.installed (poolId slots 2) h.linked).2.1
  refine ⟨?_,⟨rfl,PTree.gempty _ _,tempId 1,(PTree.gso (tempId 2) both c).trans
      (PTree.gss _ _ table),rfl⟩,
    ⟨signature,PTree.gempty _ _,tempId 2,PTree.gss _ _ both,rfl⟩⟩
  have installed : Installed h.linked (poolId slots 0) lit.source := by
    apply CompCert4Lean.Common.AST.prog_defmap_norepet _ _ (image h.linked) _ _
    · change CompCert4Lean.Lib.Coqlib.list_norepet [poolId slots 0,poolId slots 1,poolId slots 2]
      exact .cons _ (by simp [a,b]) (.cons _ (by simp [c]) (.cons _ List.not_mem_nil (.nil _)))
    · exact .head _
  obtain ⟨m,init⟩ := init_exists h.linked (by
    intro id v here
    cases here with
    | head => exact ⟨lit.source,rfl⟩
    | tail _ later => cases later with
      | tail _ last => cases last with
        | tail _ no => cases no)
  obtain ⟨block,live⟩ := global_initialized installed init
  have sym : Genv.find_symbol ge.genv_genv (poolId slots 0) = some (tempId 0) :=
    (PTree.gso (tempId 2) both b).trans ((PTree.gso (tempId 1) table a).trans (PTree.gss _ _ _))
  cases Option.some.inj (live.symbol.symm.trans sym)
  exact ⟨m,init,live⟩

theorem covered (h : Applied body callee vs consumer ref ctx)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    (h.assign size extras (tempId 0) tick).Covered := by
  obtain ⟨⟨m,_,live⟩,links⟩ := h.initialized
  refine ⟨h.ready.domain,?_⟩
  intro i
  obtain ⟨next,init⟩ := live.fill h.admitted.writable (vs i) (h.valid i)
  exact ⟨Main.noProviders,_,empty_env,PTree.empty _,next,h.entry size extras _ tick links init⟩

theorem bounds :
    (h.assign size extras b tick).bounds =
      Resource.costs ⟨fun _ => ks.length * (3 * writes body.action + 6) + 4⟩
        ⟨fun _ => parameterBytes ks⟩ CResource.zero := by
  change (h.operands size extras b tick).bounds (Resource.costs ⟨fun _ => 4⟩
    ⟨fun _ => max 0 (0 + max (parameterBytes ks) 0)⟩ CResource.zero) = _
  simp only [Nat.zero_add,Nat.max_zero,Nat.zero_max]
  exact argument_bounds size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1
    (table := poolId (scope.length + ks.length) 0) ks vs (scope.length+1) 4 (parameterBytes ks)

/-- Execute the delivered assignment from any matching state. The effect
of each argument is witnessed in order and the consumer preserves all
blocks that exist on entry to its frame. -/
theorem implements {i : I} {ge e m} (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env)
    (links : h.Links ge e)
    (init : Initialized ge (poolId (scope.length + ks.length) 0) lit.source m b (vs i)) :
    let op := h.assign size extras b tick
    let start := state.State f op.code c e le m
    Total xi ge start fun xs last =>
      (∃ final mid after, last = .State f .Sskip c e final after ∧
        PTree.get (tempId scope.length) final = some (Aggregate.scalarDatum d.kind (d.stored (out i))) ∧
        (∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
        writesFor body b ks (vs i) m mid ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block mid p) mid after ∧
        Initialized ge (poolId (scope.length + ks.length) 0) lit.source after b (afterCalls body ks (vs i))) ∧
      events xs = E0 ∧ Budget start xs last (ks.length * (3 * writes body.action + 6) + 4)
        (parameterBytes ks) 0 ∧
      extras.Holds ((h.operands size extras b tick).context ctx.store).store (size i) start xs last := by
  intro op start
  apply Total.weaken (op.guarantees i xi ge f c e le m (h.entry size extras b tick links init))
  rintro xs last ⟨⟨_,after,done,first,mid,changed,vals,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost,extra⟩
  obtain ⟨rfl,written,_,kept⟩ := argument_results size extras b tick h.admitted ⟨h.invocation,h.accounted⟩ h.names.1
    (table := poolId (scope.length + ks.length) 0) (ks := ks) (vs := vs) (start := scope.length+1) ev
  have current := written.initialized h.admitted.writable init
  have live := current.preserve (Mem.unchanged_on_implies _ _ _ _ same
    (by rintro _ _ rfl _; exact current.valid))
  unfold Certified.steps Certified.space at cost
  rw [show op.bounds = _ from h.bounds size extras b tick] at cost
  refine ⟨⟨_,_,_,done,(PTree.gss _ _ _).trans (congrArg some returned),?_,written,same,live⟩,tr,cost,extra⟩
  intro j lt
  exact (PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))).trans
    (kept j (Nat.lt_succ_of_lt lt))

end Applied

end LeanC.Native.Static.Copy
