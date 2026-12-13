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

variable {n : Nat} {ps : Fin n → Producer scope lit}
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (admitted : ∀ j, Admitted (ps j).body ctx.requiresCost)
    (permit : ∀ j, CExpr.ResourceProof ctx (call (ps j).body (admitted j) (ps j).slot) ∧
      (CFunc.withSteps.{0} (ps j).body (admitted j)).Accounted ctx (ps j).slot.toNat)
    {table : ident} {ids : Fin n → ident} {symbols : Nat → Option ident}
    (mapped : ∀ j, MapsSlot symbols (ps j).slot.toNat (ids j))

/-- At each position use the selected declaration and the state after
the preceding stores. The shared argument rule performs the conversion. -/
def arguments (table : ident) (mapped : ∀ j, MapsSlot symbols (ps j).slot.toNat (ids j)) :
    (ks : List IntKind) → (Fin ks.length → Fin n) → (I → Contents lit) → Nat →
      Arguments ctx extras size (parameters ks)
  | [], _, _, _ => .nil
  | k :: ks, pick, vs, start =>
    .cons (Argument.integer (ctx := ctx)
      (extra := (invocationContext ctx extras (bodyCost (ps (pick 0)).body extras ctx.store)).store)
      k (tempId start) (invokeAt size extras b tick vs (admitted (pick 0)) (permit (pick 0))
        table (ids (pick 0)) (tempId start) (mapped (pick 0))) (returned.delivers _ _ _))
      (arguments table mapped ks (fun j => pick j.succ)
        (fun i => (ps (pick 0)).update (vs i)) (start+1))

theorem argument_terms (table : ident) (ks : List IntKind) (pick : Fin ks.length → Fin n)
    (vs : I → Contents lit) (start : Nat) :
    (arguments size extras b tick admitted permit table mapped ks pick vs start).terms =
      actualTerms (fun j => call (ps j).body (admitted j) (ps j).slot) ks pick := by
  induction ks generalizing vs start with
  | nil => funext i; exact Fin.elim0 i
  | cons k ks ih =>
    funext i
    cases i using Fin.cases with
    | zero => rfl
    | succ j => exact congrFun (ih (fun i => pick i.succ)
        (fun i => (ps (pick 0)).update (vs i)) (start+1)) j

theorem argument_types (table : ident) (ks : List IntKind) (pick : Fin ks.length → Fin n)
    (vs : I → Contents lit) (start : Nat) :
    (arguments size extras b tick admitted permit table mapped ks pick vs start).types = ks.map intType := by
  induction ks generalizing vs start with
  | nil => rfl
  | cons k ks ih =>
    exact congrArg (List.cons (intType k)) (ih (fun i => pick i.succ) (fun i => (ps (pick 0)).update (vs i)) (start+1))

/-- Keep every intermediate memory. Each proof records the stores of
the selected function on the actual state passed to it. -/
def writesFor (ps : Fin n → Producer scope lit) (b : block) :
    (ks : List IntKind) → (Fin ks.length → Fin n) → Contents lit → mem → mem → Prop
  | [], _, _, m, last => last = m
  | _ :: ks, pick, s, m, last =>
    ∃ next, written (ps (pick 0)).body.action s b m next ∧
      writesFor ps b ks (fun j => pick j.succ) ((ps (pick 0)).update s) next last

theorem writesFor.initialized {ks : List IntKind} {pick : Fin ks.length → Fin n}
    {s : Contents lit} {m last : mem} {g table b}
    (run : writesFor ps b ks pick s m last) (writable : lit.source.form ≠ .stringStorage)
    (init : Initialized g table lit.source m b s) :
    Initialized g table lit.source last b (afterCalls ps ks pick s) := by
  induction ks generalizing s m with
  | nil => cases run; exact init
  | cons k ks ih =>
    obtain ⟨_,first,rest⟩ := run
    exact ih rest (contents_after (ps (pick 0)).body.action writable init first)

theorem argument_results {ks : List IntKind} {pick : Fin ks.length → Fin n}
    {vs : I → Contents lit} {start : Nat} {i le m tr last after vals}
    (run : (arguments size extras b tick admitted permit table mapped ks pick vs start).Eval
      i le m tr last after vals) :
    tr = E0 ∧ writesFor ps b ks pick (vs i) m after ∧
    (∀ j, vals = actuals (bindingsFor (actualValues ps ks pick (vs i)) j)) ∧
    ∀ j, j < start → PTree.get (tempId j) last = PTree.get (tempId j) le := by
  induction ks generalizing vs start le m tr vals with
  | nil =>
    obtain ⟨rfl,rfl,rfl,rfl⟩ := run
    exact ⟨rfl,rfl,fun _ => rfl,fun _ _ => rfl⟩
  | cons k ks ih =>
    obtain ⟨first,mid,next,x,rest,tail,⟨⟨u,ru,⟨rfl,write,eq⟩,rfl⟩,v,hv,rfl⟩,
      eval,_,rfl,rfl⟩ := run
    have computed := hv.unique (y := ((ps (pick 0)).body.run (vs i)).2)
      ⟨result_range (ps (pick 0)).body (vs i),(PTree.gss _ _ _).trans (congrArg some eq)⟩
    subst v
    obtain ⟨rfl,restRun,converted,kept⟩ := ih (pick := fun j => pick j.succ)
      (vs := fun j => (ps (pick 0)).update (vs j)) (start := start+1) eval
    refine ⟨rfl,⟨next,write,restRun⟩,?_,?_⟩
    · intro j
      rw [converted (j+1)]
      rfl
    · intro j before
      exact (kept j (Nat.lt_succ_of_lt before)).trans
        (PTree.gso _ _ (fun h => (Nat.ne_of_lt before) (tempId_injective h)))

theorem argument_entry (ks : List IntKind) (pick : Fin ks.length → Fin n)
    (vs : I → Contents lit) (start : Nat) {i xi g e le m}
    (link : ∀ j, Resolves g e (ids j) (.Internal (fn (admitted j) table)) [] (intType .s32))
    (init : Initialized g table lit.source m b (vs i)) :
    (arguments size extras b tick admitted permit table mapped ks pick vs start).Ready i xi g e le m := by
  induction ks generalizing vs start le m with
  | nil => exact trivial
  | cons k ks ih =>
    refine ⟨⟨link (pick 0),init⟩,?_⟩
    rintro first mid next _ ⟨⟨_,_,⟨_,write,_⟩,_⟩,_⟩
    refine ⟨ih (fun j => pick j.succ) (fun j => (ps (pick 0)).update (vs j)) (start+1)
      (contents_after (ps (pick 0)).body.action (admitted (pick 0)).writable init write),?_⟩
    intro rest last after vals ev
    exact (argument_results size extras b tick admitted permit mapped
      (ks := ks) (pick := fun j => pick j.succ) (vs := fun j => (ps (pick 0)).update (vs j))
      (start := start+1) ev).2.2.2 start (Nat.lt_succ_self _)

def argumentSteps (ps : Fin n → Producer scope lit) (j : Fin n) :=
  3 * writes (ps j).body.action + 6

theorem argument_bounds (ks : List IntKind) (pick : Fin ks.length → Fin n)
    (vs : I → Contents lit) (start time peak : Nat) :
    (arguments size extras b tick admitted permit table mapped ks pick vs start).bounds
        (Resource.costs ⟨fun _ => time⟩ ⟨fun _ => peak⟩ CResource.zero) =
      Resource.costs ⟨fun _ => sumFor (argumentSteps ps) ks pick + time⟩
        ⟨fun _ => peak⟩ CResource.zero := by
  induction ks generalizing vs start with
  | nil => rw [sumFor,Nat.zero_add]; rfl
  | cons k ks ih =>
    change sequenceCost standard oneStepCosts
      (invocationCost standard oneStepCosts (bodyCost (ps (pick 0)).body standard oneStepCosts))
      ((arguments size extras b tick admitted permit table mapped ks (fun j => pick j.succ)
        (fun i => (ps (pick 0)).update (vs i)) (start+1)).bounds _) = _
    rw [ih,body_standard]
    have eq : 1 + (1 + (3 * writes (ps (pick 0)).body.action + 2 + 1) +
        (1 + (sumFor (argumentSteps ps) ks (fun j => pick j.succ) + time))) =
        sumFor (argumentSteps ps) (k :: ks) pick + time := by
      rw [sumFor,argumentSteps]
      omega
    change Resource.costs ⟨fun _ => 1 + (1 + (3 * writes (ps (pick 0)).body.action + 2 + 1) +
        (1 + (sumFor (argumentSteps ps) ks (fun j => pick j.succ) + time)))⟩
      ⟨fun _ => max 0 (0 + max 0 (0 + max 0 (0 + peak)))⟩ CResource.zero = _
    simp only [eq,Nat.zero_add,Nat.zero_max]

namespace Applied
variable {ks : List IntKind} {vs : I → Contents lit} {d : ScalarDecl} {out : I → d.Value}
    {pick : Fin ks.length → Fin n}
    {consumer : ScalarBodyFor ks d (fun i => actualValues ps ks pick (vs i)) out}
    {ref : CVarRef (ScopedDraft scope) (CFunctionType (parameters ks) false d.type)}
    (h : Applied vs ps pick consumer ref ctx)

/-- Reserve the first global for the table. Every function's identifier
comes from its declared source slot, independent of call order. -/
def functionId (slots slot : Nat) := poolId slots (slot+1)

theorem functionId_injective {slots j k : Nat} (same : functionId slots j = functionId slots k) :
    j = k := Nat.succ.inj (poolId_injective same)

def slotMap (_ : Applied vs ps pick consumer ref ctx) (slot : Nat) :=
  if slot = ref.toNat ∨ ∃ j, slot = (ps j).slot.toNat then
    some (functionId (scope.length + ks.length) slot)
  else none

theorem names (h : Applied vs ps pick consumer ref ctx) :
    let slots := scope.length + ks.length
    (∀ j, MapsSlot h.slotMap (ps j).slot.toNat (functionId slots (ps j).slot.toNat)) ∧
      MapsSlot h.slotMap ref.toNat (functionId slots ref.toNat) := by
  intro slots
  have one (slot : Nat) (mem : slot = ref.toNat ∨ ∃ j, slot = (ps j).slot.toNat) :
      MapsSlot h.slotMap slot (functionId slots slot) := by
    refine ⟨ite_eq_left mem,?_⟩
    intro other eq
    unfold slotMap at eq
    split at eq
    · exact functionId_injective (Option.some.inj eq)
    contradiction
  exact ⟨fun j => one _ (.inr ⟨j,rfl⟩),one _ (.inl rfl)⟩

theorem permits (h : Applied vs ps pick consumer ref ctx) (j : Fin n) :
    CExpr.ResourceProof ctx (call (ps j).body (h.admitted j) (ps j).slot) ∧
      (CFunc.withSteps.{0} (ps j).body (h.admitted j)).Accounted ctx (ps j).slot.toNat :=
  ⟨h.invocation j,h.accounted j⟩

def operands (h : Applied vs ps pick consumer ref ctx) :=
  arguments size extras b tick h.admitted h.permits (poolId (scope.length + ks.length) 0)
    h.names.1 ks pick vs (scope.length+1)

variable [Supports (frameHistory (parameterBytes ks)) extras ctx.store]

def assign (h : Applied vs ps pick consumer ref ctx) :=
  scalarCall (ctx := ctx) size extras consumer h.ready ref h.resources h.consumerAccounted
    (h.operands size extras b tick) Eq (functionId (scope.length + ks.length) ref.toNat) (tempId scope.length)
    h.names.2 (fun _ => tick _)
    (congrArg ((scalarDefinition consumer h.ready).invoke ref rfl)
      (argument_terms size extras b tick h.admitted h.permits h.names.1 _ _ _ _ _))
    (argument_types size extras b tick h.admitted h.permits h.names.1 _ _ _ _ _)

def Links (h : Applied vs ps pick consumer ref ctx) (ge : genv) (e : env) :=
  let slots := scope.length + ks.length
  (∀ j, Resolves ge e (functionId slots (ps j).slot.toNat)
    (.Internal (fn (h.admitted j) (poolId slots 0))) [] (intType .s32)) ∧
  Resolves ge e (functionId slots ref.toNat) (.Internal (deliverScalar consumer h.ready).val)
    (ks.map intType) (scalarExprType d)

theorem entry {i xi ge e le m} (links : h.Links ge e)
    (init : Initialized ge (poolId (scope.length + ks.length) 0) lit.source m b (vs i)) :
    (h.assign size extras b tick).entry i xi ge e le m := by
  have ty : (h.operands size extras b tick).types = ks.map intType :=
    argument_types size extras b tick h.admitted h.permits h.names.1 _ _ _ _ _
  refine ⟨?_,argument_entry size extras b tick h.admitted h.permits h.names.1 ks pick vs _ links.1 init,?_⟩
  · rw [ty]
    exact links.2
  intro tr last after vals run
  exact ⟨i,rfl,(argument_results size extras b tick h.admitted h.permits h.names.1
    (ks := ks) (pick := pick) (vs := vs) (start := scope.length+1) run).2.2.1 0⟩

open CompCert4Lean.Common.AST (globdef prog_defmap_norepet)
open CompCert4Lean.Cfrontend

/-- Install each producer once, irrespective of the number of uses.
The consumer reuses the scalar compiler for the actual converted tuple. -/
def functions (h : Applied vs ps pick consumer ref ctx) :
    List (ident × globdef Clight.fundef Ctypes.type) :=
  let slots := scope.length + ks.length
  (functionId slots ref.toNat,.Gfun (.Internal (deliverScalar consumer h.ready).val)) ::
    List.ofFn (fun j => (functionId slots (ps j).slot.toNat,
      .Gfun (.Internal (fn (h.admitted j) (poolId slots 0)))))

def linked (h : Applied vs ps pick consumer ref ctx) : program :=
  let slots := scope.length + ks.length
  ⟨(poolId slots 0,.Gvar (global lit.source)) :: h.functions,
    [],functionId slots ref.toNat,[],PTree.empty _,rfl⟩

theorem noDuplicates (h : Applied vs ps pick consumer ref ctx) :
    ((image h.linked).prog_defs.map Prod.fst).Nodup := by
  let slots := scope.length + ks.length
  change (poolId slots 0 :: (h.functions.map Prod.fst)).Nodup
  unfold functions
  dsimp only
  erw [List.map_cons,List.map_ofFn]
  change (poolId slots 0 :: functionId slots ref.toNat ::
    List.ofFn (fun j => functionId slots (ps j).slot.toNat)).Nodup
  simp only [List.nodup_cons,List.mem_cons,List.mem_ofFn,not_or,not_exists]
  refine ⟨⟨fun eq => ?_,fun j eq => ?_⟩,fun j eq => ?_,?_⟩
  · exact Nat.zero_ne_add_one _ (poolId_injective eq)
  · exact Nat.zero_ne_add_one _ (poolId_injective eq.symm)
  · exact h.distinct j (functionId_injective eq)
  · apply List.nodup_iff_eq_of_getElem_eq.mpr
    intro i j hi hj eq
    rw [List.getElem_ofFn hi,List.getElem_ofFn hj] at eq
    exact congrArg Fin.val (h.unique _ _ (functionId_injective eq))

/-- A registered function with the requested signature resolves through
the actual CompCert global environment. -/
private theorem resolvesFunction {p : program} {id : ident} {f : Clight.fundef} {tys ret}
    (unique : ((image p).prog_defs.map Prod.fst).Nodup)
    (here : (id,.Gfun f) ∈ (image p).prog_defs)
    (signature : Clight.type_of_fundef f = .Tfunction tys ret CompCert4Lean.Common.AST.cc_default) :
    Resolves (globalenv p) empty_env id f tys ret := by
  have installed := prog_defmap_norepet _ _ (image p) _ _ (Parameters.norepet unique) here
  obtain ⟨b,sym,found⟩ := (Genv.find_def_symbol _ _ (image p) _ _).mp installed
  refine ⟨signature,PTree.gempty _ _,b,sym,?_⟩
  rw [Genv.find_funct_find_funct_ptr _ _ _ _,Genv.find_funct_ptr_iff _ _ _ _ _]
  exact found

theorem initialized (h : Applied vs ps pick consumer ref ctx) :
    let slots := scope.length + ks.length
    let ge := globalenv h.linked
    (∃ m, Genv.init_mem (image h.linked) = some m ∧
      Initialized ge (poolId slots 0) lit.source m (tempId 0)) ∧ h.Links ge empty_env := by
  intro slots ge
  have unique := h.noDuplicates
  have installed : Installed h.linked (poolId slots 0) lit.source :=
    prog_defmap_norepet _ _ (image h.linked) _ _ (Parameters.norepet unique) (.head _)
  obtain ⟨m,init⟩ := init_exists h.linked (by
    intro id v here
    cases here with
    | head => exact ⟨lit.source,rfl⟩
    | tail _ later =>
      cases later with
      | tail _ last =>
        obtain ⟨_,eq⟩ := List.mem_ofFn.mp last
        cases eq)
  obtain ⟨base,live⟩ := global_initialized installed init
  have sym : Genv.find_symbol ge.genv_genv (poolId slots 0) = some (tempId 0) := by
    have fresh := (List.nodup_cons.mp unique).1
    let start := Genv.add_global (Genv.empty_genv Clight.fundef Ctypes.type [])
      (poolId slots 0,.Gvar (global lit.source))
    apply Genv.add_globals_preserves _ _
      (fun g => Genv.find_symbol g (poolId slots 0) = some (tempId 0)) h.functions start
    · intro g id defn prev member
      have ne : poolId slots 0 ≠ id := by
        intro eq
        exact fresh (List.mem_map.mpr ⟨(id,defn),member,eq.symm⟩)
      exact (PTree.gso _ _ ne).trans prev
    · exact PTree.gss (poolId slots 0) (tempId 0) (PTree.empty block)
  cases Option.some.inj (live.symbol.symm.trans sym)
  refine ⟨⟨m,init,live⟩,fun j => resolvesFunction unique ?_ rfl,
    resolvesFunction unique (.tail _ (.head _)) ?_⟩
  · exact .tail _ (.tail _ (List.mem_ofFn.mpr ⟨j,rfl⟩))
  · exact ((deliverScalar consumer h.ready).property.installed (functionId slots ref.toNat) h.linked).2.1

theorem covered (h : Applied vs ps pick consumer ref ctx)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    (h.assign size extras (tempId 0) tick).Covered := by
  obtain ⟨⟨m,_,live⟩,links⟩ := h.initialized
  refine ⟨h.ready.domain,?_⟩
  intro i
  obtain ⟨next,init⟩ := live.fill h.writable (vs i) (h.valid i)
  exact ⟨Main.noProviders,_,empty_env,PTree.empty _,next,h.entry size extras _ tick links init⟩

theorem bounds :
    (h.assign size extras b tick).bounds =
      Resource.costs ⟨fun _ => sumFor (argumentSteps ps) ks pick + 4⟩
        ⟨fun _ => parameterBytes ks⟩ CResource.zero := by
  change (h.operands size extras b tick).bounds (Resource.costs ⟨fun _ => 4⟩
    ⟨fun _ => max 0 (0 + max (parameterBytes ks) 0)⟩ CResource.zero) = _
  simp only [Nat.zero_add,Nat.max_zero,Nat.zero_max]
  exact argument_bounds size extras b tick h.admitted h.permits h.names.1
    (table := poolId (scope.length + ks.length) 0) ks pick vs (scope.length+1) 4 (parameterBytes ks)

/-- The observable result, every producer's stores, the surviving
caller slots and the resource bounds for this particular statement. -/
def Execution (h : Applied vs ps pick consumer ref ctx) (i : I) (code : statement)
    (ge : genv) (e : env) (m : mem) (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env) :=
    let start := state.State f code c e le m
    Total xi ge start fun xs last =>
      (∃ final mid after, last = .State f .Sskip c e final after ∧
        PTree.get (tempId scope.length) final = some (Aggregate.scalarDatum d.kind (d.stored (out i))) ∧
        (∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
        writesFor ps b ks pick (vs i) m mid ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block mid p) mid after ∧
        Initialized ge (poolId (scope.length + ks.length) 0) lit.source after b (afterCalls ps ks pick (vs i))) ∧
      events xs = E0 ∧ Budget start xs last (sumFor (argumentSteps ps) ks pick + 4)
        (parameterBytes ks) 0 ∧
      extras.Holds ((h.operands size extras b tick).context ctx.store).store (size i) start xs last

/-- Execute the delivered assignment from any matching state. The effect
of each argument is witnessed in order and the consumer preserves all
blocks that exist on entry to its frame. -/
theorem implements {i : I} {ge e m} (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env)
    (links : h.Links ge e)
    (init : Initialized ge (poolId (scope.length + ks.length) 0) lit.source m b (vs i)) :
    h.Execution size extras b tick i (h.assign size extras b tick).code ge e m xi f c le := by
  let op := h.assign size extras b tick
  apply Total.weaken (op.guarantees i xi ge f c e le m (h.entry size extras b tick links init))
  rintro xs last ⟨⟨_,after,done,first,mid,changed,vals,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost,extra⟩
  obtain ⟨rfl,written,_,kept⟩ := argument_results size extras b tick h.admitted h.permits h.names.1
    (table := poolId (scope.length + ks.length) 0) (ks := ks) (pick := pick) (vs := vs) (start := scope.length+1) ev
  have current := written.initialized h.writable init
  have live := current.preserve (Mem.unchanged_on_implies _ _ _ _ same
    (by rintro _ _ rfl _; exact current.valid))
  unfold Certified.steps Certified.space at cost
  rw [show op.bounds = _ from h.bounds size extras b tick] at cost
  refine ⟨⟨_,_,_,done,(PTree.gss _ _ _).trans (congrArg some returned),?_,written,same,live⟩,tr,cost,extra⟩
  intro j lt
  exact (PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))).trans
    (kept j (Nat.lt_succ_of_lt lt))

/-- The library builds the global environment and supplies a matching
state for every source input. When the declared initializer already
supplies that input, evaluation starts directly in the initial memory.
Every matching entry executes the same delivered statement. -/
theorem delivers (h : Applied vs ps pick consumer ref ctx)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    let ge := globalenv h.linked
    let code := (h.covered size extras tick).deliver.val
    let table := poolId (scope.length + ks.length) 0
    ∃ initial, Genv.init_mem (image h.linked) = some initial ∧
      (∀ i, ∃ m, Initialized ge table lit.source m (tempId 0) (vs i) ∧
        (element lit.source = vs i → m = initial)) ∧
      ∀ i m, Initialized ge table lit.source m (tempId 0) (vs i) →
        ∀ xi f c le, h.Execution size extras (tempId 0) tick i code ge empty_env m xi f c le := by
  intro ge code table
  obtain ⟨⟨initial,start,live⟩,links⟩ := h.initialized
  refine ⟨initial,start,?_,fun i m init xi f c le =>
    h.implements size extras _ tick xi f c le links init⟩
  intro i
  by_cases same : element lit.source = vs i
  · exact ⟨initial,same ▸ live,fun _ => rfl⟩
  obtain ⟨m,init⟩ := live.fill h.writable (vs i) (h.valid i)
  exact ⟨m,init,fun eq => (same eq).elim⟩

/-- Use the actual initializer directly when it represents the input. -/
theorem from_initializer (h : Applied vs ps pick consumer ref ctx) (i : I)
    (same : element lit.source = vs i)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    ∃ m, Genv.init_mem (image h.linked) = some m ∧
      ∀ xi f c le, h.Execution size extras (tempId 0) tick i (h.covered size extras tick).deliver.val
        (globalenv h.linked) empty_env m xi f c le := by
  obtain ⟨m,init,prepare,run⟩ := h.delivers size extras tick
  obtain ⟨other,live,eq⟩ := prepare i
  rw [eq same] at live
  exact ⟨m,init,run i m live⟩

variable {other : ScopedDraft scope} (otherRules : Rules other.rs)
    [Supports storeHistory otherRules other.store]
    (otherTick : ∀ n, Tick (required otherRules) (withExtras oneStepCosts other.store) n)

/-- Changing the resource model never changes the registers or the
sequence of calls. Compare the actual argument lists without emitting
another statement. -/
private theorem argument_code
    (otherAdmission : ∀ j, Admitted (ps j).body other.requiresCost)
    (otherPermit : ∀ j, CExpr.ResourceProof other (call (ps j).body (otherAdmission j) (ps j).slot) ∧
      (CFunc.withSteps.{0} (ps j).body (otherAdmission j)).Accounted other (ps j).slot.toNat)
    (table : ident) (ks : List IntKind) (pick : Fin ks.length → Fin n)
    (vs : I → Contents lit) (start : Nat) :
    let left := arguments size extras b tick admitted permit table mapped ks pick vs start
    let right := arguments size otherRules b otherTick otherAdmission otherPermit table mapped ks pick vs start
    left.registers = right.registers ∧ ∀ body, left.wrap body = right.wrap body := by
  induction ks generalizing vs start with
  | nil => exact ⟨rfl,fun _ => rfl⟩
  | cons k ks ih =>
    have rest := ih (fun j => pick j.succ) (fun i => (ps (pick 0)).update (vs i)) (start+1)
    exact ⟨congrArg (List.cons _) rest.1,fun body => congrArg (statement.Ssequence _) (rest.2 body)⟩

/-- Fix the source declarations, operand order and consumer. Any two
contexts that admit them give exactly the same assignment and image,
even if their resource requirements and history rules differ. -/
theorem same_code (h : Applied vs ps pick consumer ref ctx)
    (h' : Applied vs ps pick consumer ref other) (size : I → Nat)
    (extras : Rules ctx.rs) (otherRules : Rules other.rs)
    [Supports storeHistory extras ctx.store] [Supports storeHistory otherRules other.store]
    [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    [Supports (frameHistory (parameterBytes ks)) otherRules other.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (otherTick : ∀ n, Tick (required otherRules) (withExtras oneStepCosts other.store) n := by exact standard_tick) :
    (h.covered size extras tick).deliver.val = (h'.covered size otherRules otherTick).deliver.val ∧
    h.linked = h'.linked := by
  refine ⟨?_,rfl⟩
  change (h.assign size extras (tempId 0) tick).code = (h'.assign size otherRules (tempId 0) otherTick).code
  rw [(h.assign size extras (tempId 0) tick).original.2.2.2.2.2,
      (h'.assign size otherRules (tempId 0) otherTick).original.2.2.2.2.2]
  have same := argument_code size extras (tempId 0) tick h.admitted h.permits h.names.1
    otherRules otherTick h'.admitted h'.permits (poolId (scope.length + ks.length) 0) ks pick vs (scope.length+1)
  unfold operands
  erw [same.2,same.1,
    argument_types size extras (tempId 0) tick h.admitted h.permits h.names.1 _ _ _ _ _,
    argument_types size otherRules (tempId 0) otherTick h'.admitted h'.permits h'.names.1 _ _ _ _ _]
  rfl

end Applied

end LeanC.Native.Static.Copy
