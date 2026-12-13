import LeanC.Native.StaticStorage
import LeanC.IntegerCall
import LeanC.Native.ParameterReturn
import LeanC.Native.TypedCall
import LeanC.Native.ScalarStorage
import LeanC.Native.Coverage

namespace LeanC.Native.IntegerCall
open LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {I : Type u} {scope : List Type} {sz : CIntSize} {sg : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    {k r : IntKind} {x y : I → Int} {bindings : I → IntegerBindings}
    {ctx : ScopedDraft scope} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

variable (size : I → Nat) (extras : Rules ctx.rs)

variable {ks : List IntKind} {vs : I → ParamValues ks} {limits : ScopedDraft (parameterTypes ks)}

def bindingsFor {ks : List IntKind} (vs : ParamValues ks) := frameBindings fixedDecl (ks := ks) vs

def localsFor := frameLocals fixedDecl

def bytes (k : IntKind) := Heap.stride (fixedDecl k)

abbrev parameterBytes := frameSize fixedDecl

/-- Sequencing closed frames reuses the maximum of their peaks. -/
theorem released (t u a b : Nat) :
    sequenceCost standard oneStepCosts
      (Resource.costs ⟨fun _ => t⟩ ⟨fun _ => a⟩ CResource.zero)
      (Resource.costs ⟨fun _ => u⟩ ⟨fun _ => b⟩ CResource.zero) =
    Resource.costs ⟨fun _ => t + u + 2⟩ ⟨fun _ => max a b⟩ CResource.zero := by
  change Resource.costs ⟨fun _ => 1 + (t + (1 + u))⟩
    ⟨fun _ => max 0 (0 + max a (0 + max 0 (0 + b)))⟩ CResource.zero = _
  rw [show 1 + (t + (1 + u)) = t + u + 2 by omega]
  simp only [Nat.zero_add,Nat.zero_max]

/-- Dispatch and resumption cost one transition apiece. The body
releases all frame storage before resumption. -/
theorem invocationReleased (steps peak : Nat) :
    invocationCost standard oneStepCosts
      (Resource.costs ⟨fun _ => steps⟩ ⟨fun _ => peak⟩ CResource.zero) =
    Resource.costs ⟨fun _ => steps + 2⟩ ⟨fun _ => peak⟩ CResource.zero := by
  change Resource.costs ⟨fun _ => 1 + (steps + 1)⟩
    ⟨fun _ => max 0 (0 + max peak (0 + 0))⟩ CResource.zero = _
  rw [show 1 + (steps + 1) = steps + 2 by omega]
  simp only [Nat.zero_add,Nat.zero_max,Nat.max_zero]

theorem invokeBounds (k : IntKind) : invocationCost standard oneStepCosts (costsFor (parameterBytes [k])) =
    Resource.costs ⟨fun _ => 4⟩ ⟨fun _ => bytes k⟩ CResource.zero := by
  exact invocationReleased 2 (bytes k)

theorem formal_types (vals : ParamValues ks) (start : Nat) :
    formals (bindingsFor vals start) = localsFor ks start := by
  exact frame_formals fixedDecl (ks := ks) vals start

theorem local_types (ks : List IntKind) (start : Nat) :
    (localsFor ks start).map Prod.snd = ks.map intType :=
  frame_types fixedDecl ks start

theorem local_bytes (g : genv) (ks : List IntKind) (start : Nat) :
    frameBytes g (localsFor ks start) = parameterBytes ks :=
  frame_size fixedDecl g ks start

def slot (j : Nat) (t : IntKind) := localPlace (tempId j) (intType t)

private theorem local_read {g : genv} {e : env} {le : temp_env} {m next : mem}
    {start j : Nat} {t : IntKind} {z : Int} {vals : ParamValues ks} {ps : List Binding}
    (bound : Bound g e ps m next) (inside : ∀ b ∈ bindingsFor vals start, b ∈ ps)
    (found : lookup vals start j = some (t,z)) :
    ExactValue g e le next (slot j t) (intValue t z) := by
  induction ks generalizing start with
  | nil => cases found
  | cons k ks ih =>
    simp only [lookup] at found
    split at found
    · rename_i eq
      subst j
      cases Option.some.inj found
      exact bound.read (inside _ (.head _)) _
    exact ih (vals := fun i => vals i.succ)
      (fun _ h => inside _ (.tail _ h)) found

variable {d : ScalarDecl} {out : I → d.Value}

/-- All scalar bodies use the same function layout. The only change from
the caller's expression compiler is how it reads a declared parameter. -/
private def returningScalar {K : Type} (decl : K → ScalarDecl) (ks : List K) (d : ScalarDecl) (code : expr) :=
  Parameters.returnExpr (frameLocals decl ks 0) (scalarExprType d) code

/-- Both delivered parameter interfaces and the stored prototype use this builder. -/
private def scalarCode {Γ : Type w} [CContext Γ] {K : Type} {ds : List ScalarDecl}
    (decl : K → ScalarDecl) (ks : List K) (term : ScalarTerm Γ ds d) :=
  returningScalar decl ks d (lowerScalarExprWith slot term)

private def scalarFunction (b : ScalarBodyFor ks d vs out) :=
  scalarCode fixedDecl ks b.term

private theorem scalarSignature (b : ScalarBodyFor ks d vs out) :
    type_of_fundef (.Internal (scalarFunction b)) =
      .Tfunction (ks.map intType) (scalarExprType d) cc_default := by
  exact scalar_signature fixedDecl ks d _

/-- The same result and return conversion hold in an arbitrary parameter
frame, including the empty frame used by a registered nullary function. -/
theorem scalarReturnAt {g e le m} (b : ScalarBodyFor ks d vs out) (i : I)
    (read : ∀ j k x, lookup (vs i) 0 j = some (k,x) →
      ExactValue g e le m (slot j k) (intValue k x)) :
    ∃ v, ScalarResult d (d.observe (out i)) v ∧
      ExactValue g e le m (lowerScalarExprWith slot b.term) v ∧
      Cop.sem_cast v (typeof (lowerScalarExprWith slot b.term)) (scalarExprType d) m = some v := by
  obtain ⟨v,rep,eval⟩ := scalar_expr_at (slot := slot) (b.evaluates i) (by intros; rfl) read
  exact ⟨v,rep,eval,return_cast (lowerScalarExprWith_type (by intros; rfl) _) rep m⟩

/-- Entry binds the converted arguments. Exit returns the exact scalar
observation and releases the entire frame, preserving old blocks. -/
private theorem scalarFrame [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (b : ScalarBodyFor ks d vs out) (i : I) (xi : ExternalCalls) (g : genv) (m : mem)
    : ∃ v after, ScalarResult d (d.observe (out i)) v ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after ∧
      ∀ post : ReturnPost, post E0 v after →
      Returns (required extras) (withExtras (costsFor (parameterBytes ks)) ctx.store) (size i) xi g
        (.Internal (scalarFunction b)) (actuals (bindingsFor (vs i) 0)) m post := by
  refine scalar_frame (ctx := ctx) (extras := extras) fixedDecl (ks := ks) (vs i)
    (code := lowerScalarExprWith slot b.term) (x := out i)
    (lowerScalarExprWith_type (by intros; rfl) _) ?_ (size i) xi g m
  refine scalar_expr_exact_with (by intros; rfl) ?_ (b.evaluates i)
  rintro _ _ _ _ ⟨_,bound⟩ _ _ _ found
  exact local_read bound (vals := vs i) (fun _ h => h) found

private theorem scalarReturns [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (b : ScalarBodyFor ks d vs out) (i : I) (xi : ExternalCalls) (g : genv) (m : mem)
    (post : ReturnPost)
    (finish : ∀ v after, ScalarResult d (d.observe (out i)) v →
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after → post E0 v after) :
    Returns (required extras) (withExtras (costsFor (parameterBytes ks)) ctx.store) (size i) xi g
      (.Internal (scalarFunction b)) (actuals (bindingsFor (vs i) 0)) m post := by
  obtain ⟨v,after,rep,kept,execute⟩ := scalarFrame (ctx := ctx) size extras b i xi g m
  exact execute post (finish v after rep kept)

def functionFor (b : BodyFor ks r vs y) : function :=
  returningScalar fixedDecl ks (.integer (.fixed r)) (lowerIntegerWith slot b.term.tree)

theorem signature (b : BodyFor ks r vs y) :
    type_of_fundef (.Internal (functionFor b)) = .Tfunction (ks.map intType) (intType r) cc_default :=
  scalarSignature b.scalar

theorem returnsFor [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (b : BodyFor ks r vs y) (i : I) (xi : ExternalCalls) (g : genv) (m : mem)
    (post : ReturnPost)
    (finish : ∀ after, Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after →
      post E0 (intValue r (y i)) after) :
    Returns (required extras) (withExtras (costsFor (parameterBytes ks)) ctx.store) (size i) xi g
      (.Internal (functionFor b)) (actuals (bindingsFor (vs i) 0)) m post := by
  apply scalarReturns (ctx := ctx) (d := .integer (.fixed r)) (out := y) size extras b.scalar i xi g m post
  intro v after rep kept
  rw [rep.2.1]
  exact finish after kept

def fn (body : Body k r x y) := functionFor body

/-- Install one function while retaining the caller's composite layouts.
This witnesses callee resolution, independently of an enclosing main. -/
def functionImage (fn : function) (id : ident) (layouts : program) : program :=
  { layouts with prog_defs := [(id,.Gfun (.Internal fn))], prog_public := [id], prog_main := id }

theorem function_resolves {fn : function} {args : List Ctypes.type} {ret : Ctypes.type}
    (sig : type_of_fundef (.Internal fn) = .Tfunction args ret cc_default)
    {id : ident} (layouts : program) {e : env} (visible : PTree.get id e = none) :
    Resolves (globalenv (functionImage fn id layouts)) e id (.Internal fn) args ret :=
  ⟨sig,visible,tempId 0,PTree.gss id (tempId 0) (PTree.empty ident),rfl⟩

theorem function_initialized (fn : function) (id : ident) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (functionImage fn id layouts)) = some m := by
  apply Static.init_exists
  intro key v here
  cases here with
  | tail _ later => cases later

def linked (body : BodyFor ks r vs y) (id : ident) (layouts : program) : program :=
  functionImage (functionFor body) id layouts

theorem resolves (body : BodyFor ks r vs y) {id : ident} (layouts : program) {e : env}
    (visible : PTree.get id e = none) :
    Resolves (globalenv (linked body id layouts)) e id (.Internal (functionFor body)) (ks.map intType) (intType r) :=
  function_resolves (signature body) layouts visible

theorem initialized (body : BodyFor ks r vs y) (id : ident) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (linked body id layouts)) = some m :=
  function_initialized _ _ _

section
variable {ds : List ScalarDecl} {args : I → ScalarDecl.Arguments ds}
    {budget : ScopedDraft (ds.map ScalarDecl.type)}

/-- An admitted mixed prototype determines one function. The same
function executes for every admitted parameter tuple and caller memory.
A resource model for frame histories may add its own target claims. -/
structure ParameterImplementation (b : ScalarDecl.Body ds d args out)
    (_ready : b.Prepared budget.forReturn) (fn : function) : Prop where
  code : fn = returnExpr (frameLocals id ds 0) (scalarExprType d) (lowerScalarExprWith slot b.term)
  signature : type_of_fundef (.Internal fn) =
    .Tfunction (ds.map scalarExprType) (scalarExprType d) cc_default
  installed : ∀ sym layouts, let image := functionImage fn sym layouts
    (∃ m, Genv.init_mem (Static.image image) = some m) ∧
    Resolves (globalenv image) empty_env sym (.Internal fn) (ds.map scalarExprType) (scalarExprType d)
  runs : ∀ {caller : List Type} {ctx : ScopedDraft caller} (extras : Rules ctx.rs)
      [Supports (frameHistory (frameSize id ds)) extras ctx.store] (i : I) (xi : ExternalCalls)
      (g : genv) (m : mem) (n : Nat),
    ∃ v after, ScalarResult d (d.observe (out i)) v ∧
      v = scalarDatum d.kind (d.stored (out i)) ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after ∧
      Returns (required extras) (withExtras (costsFor (frameSize id ds)) ctx.store) n xi g
        (.Internal fn) (actuals (frameBindings id (args i) 0)) m
        (fun tr w last => tr = E0 ∧ w = v ∧ last = after)

/-- Delivery needs only the LeanC admission proof. Both the old integer
lookup and the direct scalar parameters use the same expression compiler,
frame construction and Clight execution theorem. -/
def deliverParameters (b : ScalarDecl.Body ds d args out) (ready : b.Prepared budget.forReturn) :
    { fn : function // ParameterImplementation b ready fn } := by
  let code := lowerScalarExprWith slot b.term
  have sig := scalar_signature id ds d code
  refine ⟨scalarCode id ds b.term,rfl,sig,
    fun sym layouts => ⟨function_initialized _ _ _,function_resolves sig layouts (PTree.gempty _ _)⟩,?_⟩
  intro caller ctx extras support i xi g m n
  have evaluated := scalar_expr_exact_in (slot := slot)
    (fun _ _ => rfl) (fun _ _ _ _ bad => by contradiction) (read_input (args i)) (b.evaluates i)
  obtain ⟨v,after,rep,kept,run⟩ :=
    scalar_frame (ctx := ctx) (extras := extras) id (ks := ds) (args i) (x := out i)
      (lowerScalarExprWith_type (fun _ _ => rfl) b.term) evaluated n xi g m
  exact ⟨v,after,rep,scalar_stored (x := out i) rep,kept,run _ ⟨rfl,rfl,rfl⟩⟩

/-- Instantiate the general execution proof with the standard target
model. The returned datum is fixed by the declared source observation. -/
theorem ParameterImplementation.returns {b : ScalarDecl.Body ds d args out}
    {ready : b.Prepared budget.forReturn} {fn : function} (checked : ParameterImplementation b ready fn)
    (i : I) (xi : ExternalCalls) (g : genv) (m : mem) (n : Nat) :
    Returns standard (costsFor (frameSize id ds)) n xi g (.Internal fn) (actuals (frameBindings id (args i) 0)) m
      (fun tr v after => tr = E0 ∧ ScalarResult d (d.observe (out i)) v ∧
        v = scalarDatum d.kind (d.stored (out i)) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  obtain ⟨v,after,rep,bits,kept,run⟩ := checked.runs (ctx := ScopedDraft.empty []) .nil i xi g m n
  intro k hk
  apply Total.weaken (run k hk)
  rintro xs last ⟨⟨w,lastMem,done,quiet,rfl,rfl⟩,bound⟩
  exact ⟨⟨w,lastMem,done,quiet,rep,bits,kept⟩,bound⟩

theorem parameter_delivery_iff (b : ScalarDecl.Body ds d args out)
    (ctx : ScopedDraft (ds.map ScalarDecl.type)) :
    (∃ (h : b.Prepared ctx.forReturn) (fn : function), ParameterImplementation b h fn ∧
      ∀ other, ParameterImplementation b h other → other = fn) ↔ b.Prepared ctx.forReturn := by
  refine ⟨fun ⟨h,_⟩ => h,fun h => ?_⟩
  let delivered := deliverParameters b h
  exact ⟨h,delivered.val,delivered.property,fun _ k => k.code.trans delivered.property.code.symm⟩

theorem parameter_limits (b : ScalarDecl.Body ds d args out) (work cells : Nat) :
    let ctx := (ScopedDraft.empty (ds.map ScalarDecl.type)).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)
    (∃ (h : b.Prepared ctx.forReturn) (fn : function), ParameterImplementation b h fn ∧
      ∀ other, ParameterImplementation b h other → other = fn) ↔
        Nonempty I ∧ exprTimeFn b.term.expr 0 + 1 ≤ work ∧ ds.length ≤ cells := by
  intro ctx
  rw [parameter_delivery_iff]
  simpa only [List.length_map] using b.return_fits_iff work cells

end

/-- Delivery fixes the exact return expression, activation costs, signature
and initialization. Execution applies in every environment and memory,
including the memory left by the last argument of a call. -/
structure ScalarImplementation (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn)
    (fn : function) : Prop where
  executable : (scalarDefinition b ready).Executable
  domain : Nonempty I
  resources : CExpr.ResourceProof limits b.term.expr
  accepted : limits.requiresCost ⟨(scalarDefinition b ready).declaredTime⟩
    ⟨(scalarDefinition b ready).declaredMem⟩
  additional : limits.requiresResources (SourceCosts.activation (b.term.expr.operationCharges none)
    (parameterTypes ks).length)
  usage : ∀ n t m, let f := scalarDefinition b ready
    f.usage n t m ↔ t = f.declaredTime n ∧ m = f.declaredMem n
  code : fn.fn_body = .Sreturn (some (lowerScalarExprWith slot b.term))
  installed : ∀ id layouts, let image := functionImage fn id layouts
    (∃ m, Genv.init_mem (Static.image image) = some m) ∧
    Resolves (globalenv image) empty_env id (.Internal fn) (ks.map intType) (scalarExprType d)
  returns : ∀ i xi g m n, Returns standard (costsFor (parameterBytes ks)) n xi g
    (.Internal fn) (actuals (bindingsFor (vs i) 0)) m
    (fun tr v after => tr = E0 ∧ ScalarResult d (d.observe (out i)) v ∧
      v = scalarDatum d.kind (d.stored (out i)) ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after)

def deliverScalar (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :
    {fn : function // ScalarImplementation b ready fn} := by
  obtain ⟨exec,dom,proof,cost,more⟩ := scalar_admitted b ready
  refine ⟨scalarFunction b,exec,dom,proof,cost,more,?_,rfl,?_,?_⟩
  · intro n t m f
    unfold f
    have h := scalar_costs b ready n
    rw [h.1,h.2.1]
    exact h.2.2 t m
  · exact fun id layouts => ⟨function_initialized _ _ _,function_resolves (scalarSignature b)
      layouts (PTree.gempty _ _)⟩
  · intro i xi g m n
    exact scalarReturns (ctx := ScopedDraft.empty []) (fun _ => n) .nil b i xi g m _
      (fun _ _ rep kept => ⟨rfl,rep,scalar_stored (x := out i) rep,kept⟩)

/-- The continuation after a call can use the very memory returned by the
parameter frame. Every execution reaches this same value and memory. -/
theorem delivered_frame (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn)
    (i : I) (xi : ExternalCalls) (g : genv) (m : mem) :
    ∃ v after, ScalarResult d (d.observe (out i)) v ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after ∧
      Returns standard (costsFor (parameterBytes ks)) 0 xi g (.Internal (deliverScalar b ready).val)
        (actuals (bindingsFor (vs i) 0)) m (fun tr w last => tr = E0 ∧ w = v ∧ last = after) := by
  obtain ⟨v,after,rep,kept,execute⟩ :=
    scalarFrame (ctx := ScopedDraft.empty []) (fun _ => 0) .nil b i xi g m
  exact ⟨v,after,rep,kept,execute _ ⟨rfl,rfl,rfl⟩⟩

/-- Recover a parameterized function from the stored type witnesses.
The proof of the exact source definition rules out a missing witness
or a body whose bindings do not describe those parameters. -/
private def storedCode : CFunc → Option function
  | @CFunc.withBody _ _ _ ps _ _ (.scalar (a := a) _) =>
    (declaredKinds ps).map (fun kinds => scalarCode fixedDecl kinds a.term)
  | _ => none

private theorem storedCode_eq (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :
    storedCode (scalarDefinition b ready) = some (deliverScalar b ready).val := by
  change (declaredKinds (parameters ks)).map (fun kinds => scalarCode fixedDecl kinds b.term) = _
  rw [declared_parameters]
  rfl

def storedFunction {f : CFunc} (proof : f.ParameterBody) : function :=
  (storedCode f).get (by
    obtain ⟨_,_,_,_,_,_,b,ready,rfl⟩ := proof
    rw [storedCode_eq b ready]
    rfl)

theorem stored_eq (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn)
    (proof : (scalarDefinition b ready).ParameterBody) :
    storedFunction proof = (deliverScalar b ready).val :=
  Option.get_of_eq_some _ (storedCode_eq b ready)

theorem delivered_signature (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :
    type_of_fundef (.Internal (deliverScalar b ready).val) =
      .Tfunction (ks.map intType) (scalarExprType d) cc_default :=
  scalarSignature b

namespace PreparedReturn
variable {K : Type} {decl : K → ScalarDecl} {keys : List K}
    {values : I → (j : Fin keys.length) → (decl (keys.get j)).Input}
    {term : CExpr (ScopedDraft (keys.map fun k => (decl k).type)) d.type}

/-- Select the already delivered function. The caller never lowers the
body again or supplies an independent implementation. -/
def fn (p : PreparedReturn decl keys values d out term) : function := by
  cases p with
  | integer b ready => exact (deliverScalar b ready).val
  | scalar b ready => exact (deliverParameters b ready).val

theorem signature (p : PreparedReturn decl keys values d out term) :
    type_of_fundef (.Internal p.fn) =
      .Tfunction (keys.map fun k => scalarExprType (decl k)) (scalarExprType d) cc_default := by
  cases p with
  | integer b ready => exact delivered_signature b ready
  | scalar b ready => exact (deliverParameters b ready).property.signature

/-- Preserve the caller's additional target observations on the actual
frame history. Both parameter interfaces use the delivered function. -/
theorem returnsIn (p : PreparedReturn decl keys values d out term)
    [Supports (frameHistory (frameSize decl keys)) extras ctx.store]
    (i : I) (xi : ExternalCalls) (g : genv) (m : mem) (n : Nat) :
    ∃ v after, ScalarResult d (d.observe (out i)) v ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
      Returns (required extras) (withExtras (costsFor (frameSize decl keys)) ctx.store) n xi g (.Internal p.fn)
        (actuals (frameBindings decl (values i) 0)) m (fun tr w last => tr = E0 ∧ w = v ∧ last = after) := by
  cases p with
  | integer b ready =>
    obtain ⟨v,after,rep,kept,execute⟩ := scalarFrame (ctx := ctx) (fun _ => n) extras b i xi g m
    exact ⟨v,after,rep,kept,execute _ ⟨rfl,rfl,rfl⟩⟩
  | scalar b ready =>
    obtain ⟨v,after,obs,_,kept,run⟩ := (deliverParameters b ready).property.runs (ctx := ctx) extras i xi g m n
    exact ⟨v,after,obs,kept,run⟩

theorem returns (p : PreparedReturn decl keys values d out term)
    (i : I) (xi : ExternalCalls) (g : genv) (m : mem) :
    ∃ v after, ScalarResult d (d.observe (out i)) v ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
      Returns standard (costsFor (frameSize decl keys)) 0 xi g (.Internal p.fn)
        (actuals (frameBindings decl (values i) 0)) m (fun tr w last => tr = E0 ∧ w = v ∧ last = after) :=
  p.returnsIn (ctx := ScopedDraft.empty []) .nil i xi g m 0

end PreparedReturn

/-- One argument rule for both representations of a prepared return.
The callee fixes the source charges, Clight function and converted inputs. -/
private def frameCall {K : Type} {decl : K → ScalarDecl} {keys : List K} {J : Type w}
    {inputs : J → (j : Fin keys.length) → (decl (keys.get j)).Input} {result : J → d.Value}
    {term : CExpr (ScopedDraft (keys.map fun k => (decl k).type)) d.type}
    (p : PreparedReturn decl keys inputs d result term)
    (bits : J → Int) (range : ∀ j, scalarRange d.kind (bits j))
    (rep : ∀ j v, ScalarResult d (d.observe (result j)) v → v = scalarDatum d.kind (bits j))
    (callee : CVarRef (ScopedDraft scope) (CFunctionType (CVarScope.ofScalars decl keys) false d.type))
    {source : CExpr (ScopedDraft scope) d.type} (resources : CExpr.ResourceProof ctx source)
    (accounted : p.definition.Accounted ctx callee.toNat)
    (as : Arguments ctx extras size (CVarScope.ofScalars decl keys))
    (allowed : I → J → Prop) {mapping : Nat → Option ident} (id dst : ident)
    (linked : MapsSlot mapping callee.toNat id)
    [Supports (frameHistory (frameSize decl keys)) extras ctx.store]
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (original : as.source (d := d) p.definition callee p.contract.1 = source)
    (agree : as.types = keys.map fun k => scalarExprType (decl k)) :=
  certifyCallIn (d := d) ctx extras size mapping p.definition id dst callee p.contract.1 as
    (by rw [original]; exact resources) accounted (.Internal p.fn) linked
    (by rw [agree]; exact p.signature) (costsFor (frameSize decl keys)) ctx.store
    (fun i _ _ args _ => ∃ j, allowed i j ∧ args = actuals (frameBindings decl (inputs j) 0))
    (fun i args m tr v after =>
      tr = E0 ∧ Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after ∧
      ∃ j, allowed i j ∧ args = actuals (frameBindings decl (inputs j) 0) ∧ v = scalarDatum d.kind (bits j))
    tick
    (by
      rintro i xi g _ m ⟨j,ok,rfl⟩ k hk
      obtain ⟨v,after,read,same,run⟩ := p.returnsIn (ctx := ctx) extras j xi g m (size i)
      apply Total.weaken (run k hk)
      rintro xs last ⟨⟨_,_,done,quiet,rfl,rfl⟩,cost⟩
      exact ⟨⟨_,_,done,quiet,same,j,ok,rfl,rep j _ read⟩,cost⟩)
    (by
      rintro _ _ _ _ _ _ ⟨_,_,j,_,_,rfl⟩
      exact ⟨_,range j,rfl⟩)

/-- Every typed return can consume an ordered argument list, including
operands which write into the caller's memory. -/
def PreparedReturn.call {K : Type} {decl : K → ScalarDecl} {keys : List K} {J : Type w}
    {inputs : J → (j : Fin keys.length) → (decl (keys.get j)).Input} {result : J → d.Value}
    {term : CExpr (ScopedDraft (keys.map fun k => (decl k).type)) d.type}
    (p : PreparedReturn decl keys inputs d result term)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType (CVarScope.ofScalars decl keys) false d.type))
    {source : CExpr (ScopedDraft scope) d.type} (resources : CExpr.ResourceProof ctx source)
    (accounted : p.definition.Accounted ctx callee.toNat)
    (as : Arguments ctx extras size (CVarScope.ofScalars decl keys))
    (allowed : I → J → Prop) {mapping : Nat → Option ident} (id dst : ident)
    (linked : MapsSlot mapping callee.toNat id)
    [Supports (frameHistory (frameSize decl keys)) extras ctx.store]
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (original : as.source (d := d) p.definition callee p.contract.1 = source := by rfl)
    (agree : as.types = keys.map fun k => scalarExprType (decl k) := by rfl) :=
  frameCall size extras p (fun j => d.stored (result j))
    (fun _ => d.stored_range _) (fun j _ h => scalar_stored (x := result j) h)
    callee resources accounted as allowed id dst linked tick original agree

/-- A checked scalar body can return any scalar, including exact floating
payloads. Both the source activation and the entire invocation must fit. -/
def scalarCall {J : Type w} {inputs : J → ParamValues ks} {result : J → d.Value}
    (b : ScalarBodyFor ks d inputs result) (ready : b.Prepared limits.forReturn)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType (parameters ks) false d.type))
    {source : CExpr (ScopedDraft scope) d.type} (resources : CExpr.ResourceProof ctx source)
    (accounted : (scalarDefinition b ready).Accounted ctx callee.toNat)
    (as : Arguments ctx extras size (parameters ks))
    (allowed : I → J → Prop) {mapping : Nat → Option ident} (id dst : ident)
    (linked : MapsSlot mapping callee.toNat id)
    [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (original : as.source (d := d) (scalarDefinition b ready) callee rfl = source := by rfl)
    (agree : as.types = ks.map intType := by rfl) :=
  PreparedReturn.call (ctx := ctx) size extras (.integer b ready)
    callee resources accounted as allowed id dst linked tick original agree

/-- Fixed-width integers already carry their range proof. Their native
value needs no additional conversion in the caller's result contract. -/
def callFor {J : Type w} {inputs : J → ParamValues ks} {out : J → Int}
    (b : BodyFor ks r inputs out)
    (ready : b.scalar.Prepared limits.forReturn)
    (callee : CVarRef (ScopedDraft scope)
      (CFunctionType (parameters ks) false (IntegerDecl.fixed r).type))
    {source : CExpr (ScopedDraft scope) (IntegerDecl.fixed r).type}
    (resources : CExpr.ResourceProof ctx source)
    (accounted : (definition b ready).Accounted ctx callee.toNat)
    (as : Arguments ctx extras size (parameters ks))
    (allowed : I → J → Prop) {mapping : Nat → Option ident} (id dst : ident)
    (linked : MapsSlot mapping callee.toNat id)
    [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (original : as.source (d := .integer (.fixed r)) (definition b ready) callee rfl = source := by rfl)
    (agree : as.types = ks.map intType := by rfl) :=
  frameCall (d := .integer (.fixed r)) (result := out) size extras (.integer b.scalar ready) out (fun j => (b.evaluates j).range)
    (fun _ _ h => h.2.1) callee resources accounted as allowed id dst linked tick original agree

def symbols (key : Nat) (id : ident) (other : Nat) :=
  if other = key then some id else none

theorem named (key : Nat) (id : ident) : MapsSlot (symbols key id) key id := by
  simp [MapsSlot,symbols]

section
variable {origin : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (op : Certified ctx extras a origin size pre post)

/-- A silent integer operand can inspect memory. It sets only the fresh
temporary. The following conversion uses the operand's actual source type. -/
def ReadResult (_op : Certified ctx extras a origin size pre post) (x : I → Int) :=
  ∀ i le m tr last after, post i le m tr last after →
    tr = E0 ∧ after = m ∧ InRange (.ofCType sz sg) (x i) ∧
    last = PTree.set (tempId scope.length) (intValue (.ofCType sz sg) (x i)) le

def readArgs (op : Certified ctx extras a origin size pre post)
    (read : ReadResult size extras op x) (k : IntKind) : Arguments ctx extras size (params k) :=
  .cons (Argument.integer (ctx := ctx) (extra := ctx.store) (extras := extras)
    (size := size) k (tempId scope.length) op (by
      intro i le m tr last after out
      obtain ⟨_,_,range,rfl⟩ := read i le m tr last after out
      exact ⟨_,range,PTree.gss _ _ _⟩)) .nil

variable (read : ReadResult size extras op x)

theorem read_terms (k : IntKind) :
    (readArgs size extras op read k).terms = terms k a := by
  funext i
  match i with
  | ⟨0,_⟩ => rfl

theorem read_original (callee : Callee scope k r) (body : Body k r x y)
    (ready : body.scalar.Prepared (CExpr.constantLimits (parameterTypes [k])).forReturn) :
    (readArgs size extras op read k).source (d := .integer (.fixed r)) (definition body ready) callee rfl =
      invoke callee a body :=
  congrArg ((definition body ready).invoke callee rfl) (read_terms size extras op read k)

theorem read_eval (k : IntKind) {i le m tr last after vs}
    (run : (readArgs size extras op read k).Eval i le m tr last after vs) :
    post i le m tr last after ∧ tr = E0 ∧ after = m ∧ vs = [intValue k (convertInt k (x i))] ∧
    ∀ other, other ≠ tempId scope.length → PTree.get other last = PTree.get other le := by
  obtain ⟨_,⟨out,z,held,rfl⟩,rfl⟩ := Argument.eval_one _ run
  obtain ⟨rfl,rfl,range,rfl⟩ := read _ _ _ _ _ _ out
  have eq := held.unique (y := x i) ⟨range,PTree.gss _ _ _⟩
  subst z
  exact ⟨out,rfl,rfl,rfl,fun _ ne => PTree.gso _ _ ne⟩

end

section
variable [SupportsPure extras ctx.store]

theorem control_read (arg : Control.Prepared ctx tree bindings x) :
    ReadResult size extras (arg.assign size extras) x := by
  rintro i _ _ _ _ _ ⟨rfl,rfl,_,rfl⟩
  obtain ⟨_,run⟩ := arg.defined i
  exact ⟨rfl,rfl,run.range,rfl⟩

def unaryArgs (arg : Control.Prepared ctx tree bindings x) (k : IntKind) : Arguments ctx extras size (params k) :=
  readArgs size extras (arg.assign size extras) (control_read size extras arg) k

theorem unary_terms (arg : Control.Prepared ctx tree bindings x) (k : IntKind) :
    (unaryArgs size extras arg k).terms = terms k a :=
  read_terms size extras _ (control_read size extras arg) k

theorem unary_eval (arg : Control.Prepared ctx tree bindings x) (k : IntKind) {i le m tr last after vs}
    (run : (unaryArgs size extras arg k).Eval i le m tr last after vs) :
    tr = E0 ∧ after = m ∧ vs = [intValue k (convertInt k (x i))] ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    ∀ other, other ≠ tempId scope.length → PTree.get other last = PTree.get other le := by
  obtain ⟨out,quiet,same,values,rest⟩ :=
    read_eval size extras _ (control_read size extras arg) k run
  exact ⟨quiet,same,values,out.2.2.1,rest⟩

end

namespace Prepared
variable (h : Prepared ctx tree bindings x callee body) [SupportsPure extras ctx.store]

def args (h : Prepared ctx tree bindings x callee body) : Arguments ctx extras size (params k) :=
  unaryArgs size extras h.arg k

theorem original :
    (h.args size extras).source (d := .integer (.fixed r)) h.implementation callee rfl =
      invoke callee a body :=
  read_original size extras _ (control_read size extras h.arg) callee body h.bodyReady

theorem eval {i le m tr last after vs}
    (run : (h.args size extras).Eval i le m tr last after vs) :
    tr = E0 ∧ after = m ∧ vs = [intValue k (convertInt k (x i))] ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    ∀ other, other ≠ tempId scope.length → PTree.get other last = PTree.get other le :=
  unary_eval size extras h.arg k run

variable [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)

def callRead {origin : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (op : Certified ctx extras a origin size pre post)
    (read : ReadResult size extras op x)
    (callee : Callee scope k r) (body : Body k r x y)
    (ready : body.scalar.Prepared (CExpr.constantLimits (parameterTypes [k])).forReturn)
    (resources : CExpr.ResourceProof ctx (invoke callee a body))
    (accounted : (contract body).Accounted ctx callee.toNat)
    (id dst : ident) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  letI : Supports (frameHistory (parameterBytes [k])) extras ctx.store :=
    inferInstanceAs (Supports (frameHistory (bytes k)) extras ctx.store)
  callFor size extras body ready callee resources accounted (readArgs size extras op read k)
    Eq id dst (named callee.toNat id) (fun _ => tick _)
    (read_original size extras op read callee body ready)

def call (h : Prepared ctx tree bindings x callee body) (id dst : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  callRead size extras (h.arg.assign size extras) (control_read size extras h.arg)
    callee body h.bodyReady h.resources h.accounted id dst tick

def entry (body : Body k r x y) (scope : List Type) (bindings : I → IntegerBindings)
    (id : ident) : Entry I := fun i _ g e le _ =>
  Resolves g e id (.Internal (fn body)) [intType k] (intType r) ∧
    IntegerMatches ((bindings i).inScope scope) le

def result (r : IntKind) (scope : List Type) (bindings : I → IntegerBindings)
    (y : I → Int) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    (∀ other, other ≠ tempId scope.length → PTree.get other last = PTree.get other le) ∧
    HoldsInt last (tempId scope.length) r (y i)

def saved (r : IntKind) (scope : List Type) (offset : Nat) (bindings : I → IntegerBindings)
    (y : I → Int) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    (∀ other, other ≠ tempId scope.length →
      other ≠ tempId (scope.length + offset) → PTree.get other last = PTree.get other le) ∧
    HoldsInt last (tempId (scope.length + offset)) r (y i)

/-- One call rule for a pure control operand or an actual memory read.
The caller proves that its entry implies the operand's entry. The body
is checked on the conversion of precisely the value established there. -/
def assignReadAt {origin : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (op : Certified ctx extras a origin size pre post)
    (read : ReadResult size extras op x)
    (input : Entry I) (bindings : I → IntegerBindings)
    (supply : ∀ i xi g e le m, input i xi g e le m →
      pre i xi g e le m ∧ IntegerMatches ((bindings i).inScope scope) le)
    (callee : Callee scope k r) (body : Body k r x y)
    (ready : body.scalar.Prepared (CExpr.constantLimits (parameterTypes [k])).forReturn)
    (resources : CExpr.ResourceProof ctx (invoke callee a body))
    (accounted : (contract body).Accounted ctx callee.toNat)
    (id : ident) (offset : Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :
    let actual := readArgs size extras op read k
    Certified (actual.context ctx.store) extras (invoke callee a body)
      (fun src code => src = actual.source (d := .integer (.fixed r))
        (definition body ready) callee rfl ∧ actual.origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = actual.wrap (callCode (some (tempId (scope.length + offset))) id
          [intType k] (intType r) actual.registers))
      size (fun i xi g e le m =>
        Resolves g e id (.Internal (fn body)) [intType k] (intType r) ∧ input i xi g e le m)
      (saved r scope offset bindings y) := by
  intro actual
  let c := callRead size extras op read callee body ready resources accounted
    id (tempId (scope.length + offset)) tick
  refine ⟨resources.transfer rfl,c.code,c.bounds,
    ⟨(read_original size extras op read callee body ready).symm,
      c.original.2.1,c.original.2.2.1,c.original.2.2.2.2.2⟩,?_⟩
  rintro i xi g f cont e le m ⟨link,entry⟩
  obtain ⟨start,matched⟩ := supply i xi g e le m entry
  apply Total.weaken (c.execute i xi g f cont e le m ⟨link,Argument.ready_one _ start,?_⟩)
  · rintro _ _ ⟨⟨last,after,eq,_,_,_,_,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost⟩
    obtain ⟨_,first,rfl,_,unchanged⟩ := read_eval size extras op read k ev
    rw [first] at tr
    refine ⟨⟨_,_,eq,tr,same,?_,?_,(body.evaluates i).range,?_⟩,cost⟩
    · intro j t z found
      have lt := (IntegerBindings.inScope_slot found).1
      have fresh : tempId j ≠ tempId (scope.length + offset) := by
        intro clash
        have := tempId_injective clash
        omega
      have diff : tempId j ≠ tempId scope.length := fun clash => Nat.ne_of_lt lt (tempId_injective clash)
      exact (PTree.gso _ _ fresh).trans ((unchanged _ diff).trans (matched j t z found))
    · exact fun other arg ret => (PTree.gso _ _ ret).trans (unchanged other arg)
    · exact (PTree.gss _ _ _).trans (congrArg some returned)
  · exact fun _ _ _ _ ev => ⟨_,rfl,(read_eval size extras op read k ev).2.2.2.1⟩

/-- Restore the original target requirements only with a proof that
the argument, frame and dispatch estimates jointly satisfy them. -/
def assignReadIn {origin : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (op : Certified ctx extras a origin size pre post)
    (read : ReadResult size extras op x) (bindings : I → IntegerBindings)
    (callee : Callee scope k r) (body : Body k r x y)
    (ready : body.scalar.Prepared (CExpr.constantLimits (parameterTypes [k])).forReturn)
    (resources : CExpr.ResourceProof ctx (invoke callee a body))
    (accounted : (contract body).Accounted ctx callee.toNat)
    (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : ∀ n s xs t, extras.Holds ((readArgs size extras op read k).context ctx.store).store n s xs t →
      extras.Holds ctx.store n s xs t) :
    let actual := readArgs size extras op read k
    Certified ctx extras (invoke callee a body)
      (fun src code => src = actual.source (d := .integer (.fixed r))
        (definition body ready) callee rfl ∧ actual.origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = actual.wrap (callCode (some (tempId scope.length)) id
          [intType k] (intType r) actual.registers))
      size (fun i xi g e le m => Resolves g e id (.Internal (fn body)) [intType k] (intType r) ∧
        pre i xi g e le m ∧ IntegerMatches ((bindings i).inScope scope) le)
      (result r scope bindings y) := by
  intro actual
  let c := assignReadAt size extras op read
    (fun i xi g e le m => pre i xi g e le m ∧ IntegerMatches ((bindings i).inScope scope) le)
    bindings (fun _ _ _ _ _ _ ok => ok) callee body ready resources accounted id 0 tick
  refine ⟨resources,c.code,c.bounds,c.original,?_⟩
  intro i xi g f k e le m h
  apply Total.weaken (c.execute i xi g f k e le m h)
  rintro xs last ⟨⟨_,_,done,out⟩,time,space,extra⟩
  exact ⟨⟨_,_,done,out.1,out.2.1,out.2.2.1,fun j ne => out.2.2.2.1 j ne ne,out.2.2.2.2⟩,
    time,space,limits _ _ _ _ extra⟩

/-- A saved call result may need to survive evaluation of another operand.
Place it above the caller's input slots. Only the scratch slot and this
destination may be modified. -/
def assignAt (h : Prepared ctx tree bindings x callee body) (id : ident) (offset : Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    Certified ((h.args size extras).context ctx.store) extras (invoke callee a body)
      (fun src code => src = (h.args size extras).source (d := .integer (.fixed r))
        h.implementation callee rfl ∧ (h.args size extras).origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = (h.args size extras).wrap (callCode (some (tempId (scope.length + offset))) id
          [intType k] (intType r) (h.args size extras).registers))
      size (entry body scope bindings id) (saved r scope offset bindings y) := by
  exact assignReadAt size extras (h.arg.assign size extras) (control_read size extras h.arg)
    (fun i _ _ _ le _ => IntegerMatches ((bindings i).inScope scope) le) bindings
    (fun _ _ _ _ _ _ ok => ⟨ok,ok⟩) callee body h.bodyReady h.resources h.accounted id offset tick

/-- The code uses the first fresh slot for the argument and overwrites it
only on return. The caller needs just its own bindings and the linked function. -/
def assign (h : Prepared ctx tree bindings x callee body) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    Certified ((h.args size extras).context ctx.store) extras (invoke callee a body)
      (fun src code => src = (h.args size extras).source (d := .integer (.fixed r))
        h.implementation callee rfl ∧ (h.args size extras).origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = (h.args size extras).wrap (callCode (some (tempId scope.length)) id
          [intType k] (intType r) (h.args size extras).registers))
      size (entry body scope bindings id) (result r scope bindings y) := by
  exact (h.assignAt size extras id 0 tick).mapPost (result r scope bindings y)
    fun _ _ _ _ _ _ out =>
      ⟨out.1,out.2.1,out.2.2.1,fun j ne => out.2.2.2.1 j ne ne,out.2.2.2.2⟩

def operand (h : Prepared ctx tree bindings x callee body) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  Argument.scalar (d := .integer (.fixed r)) (ctx := ctx) (extras := extras) (size := size)
    (extra := ((h.args size extras).context ctx.store).store)
    (tempId scope.length) (h.assign size extras id tick)
    (by rintro i _ _ _ _ _ ⟨_,_,_,_,held⟩; exact ⟨_,held⟩)

theorem observed (id : ident) {i le m tr last after z}
    (run : (h.operand size extras id tick).post i le m tr last after z) :
    tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧ z = y i := by
  obtain ⟨⟨silent,same,kept,_,held⟩,range,read⟩ := run
  exact ⟨silent,same,kept,(held.unique (y := z) ⟨range,read⟩).symm⟩

end Prepared

/-- Exact admission for a complete generated function, for any source
requirement. An inhabited domain and both cost checks suffice. -/
theorem scalar_delivery_iff (b : ScalarBodyFor ks d vs out) (ctx : ScopedDraft (parameterTypes ks)) :
    (∃ (ready : b.Prepared ctx.forReturn) (fn : function), ScalarImplementation b ready fn) ↔
      Nonempty I ∧ CExpr.ResourceProof ctx b.term.expr ∧
        ctx.requiresCost ⟨CFunc.returnWork b.term.expr⟩ ⟨CFunc.returnCells b.term.expr⟩ ∧
        ctx.requiresResources (SourceCosts.activation (b.term.expr.operationCharges none)
          (parameterTypes ks).length) := by
  constructor
  · rintro ⟨_,_,cert⟩
    exact ⟨cert.domain,cert.resources,cert.accepted,cert.additional⟩
  · rintro ⟨dom,ok⟩
    have ready : b.Prepared ctx.forReturn := ⟨(CExpr.ResourceProof.return_iff _ _).mpr ok,dom⟩
    exact ⟨ready,_,(deliverScalar b ready).property⟩

section
variable {budget : ScopedDraft (parameterTypes [k])}
    (arg : Control.Prepared ctx tree bindings x)
    (b : ScalarBodyFor [k] d (fun i => singleton k (x i)) out)
    (ready : b.Prepared budget.forReturn)
    (ref : CVarRef (ScopedDraft scope) (CFunctionType (params k) false d.type))
    (admitCall : CExpr.ResourceProof ctx ((scalarDefinition b ready).invoke ref rfl (terms k a)))
    (accounted : (scalarDefinition b ready).Accounted ctx ref.toNat)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (id : ident)

/-- The argument's actual converted result indexes the scalar body. The
caller needs no proof about argument registers or frame initialization. -/
def assignScalar (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) :=
  letI : Supports (frameHistory (parameterBytes [k])) extras ctx.store :=
    inferInstanceAs (Supports (frameHistory (bytes k)) extras ctx.store)
  scalarCall (ctx := ctx) size extras b ready ref admitCall accounted (unaryArgs size extras arg k)
    Eq id (tempId scope.length) (named ref.toNat id) (fun _ => tick _)
    (congrArg ((scalarDefinition b ready).invoke ref rfl) (unary_terms size extras arg k))

theorem scalar_entry (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i xi ge e le m}
    (link : Resolves ge e id (.Internal (deliverScalar b ready).val) [intType k] (scalarExprType d))
    (matched : IntegerMatches ((bindings i).inScope scope) le) :
    (assignScalar size extras arg b ready ref admitCall accounted id tick).entry i xi ge e le m :=
  ⟨link,Argument.ready_one _ matched,
    fun _ _ _ _ ev => ⟨_,rfl,(unary_eval size extras arg k ev).2.2.1⟩⟩

theorem scalar_covered (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) :
    (assignScalar size extras arg b ready ref admitCall accounted id tick).Covered := by
  let layouts : program := ⟨[],[],id,[],PTree.empty _,rfl⟩
  obtain ⟨⟨m,_⟩,resolved⟩ := (deliverScalar b ready).property.installed id layouts
  exact ⟨arg.domain,fun i => ⟨Main.noProviders,_,empty_env,_,m,
    scalar_entry size extras arg b ready ref admitCall accounted id tick resolved ((bindings i).initialized scope)⟩⟩

/-- Observable result, preserved caller slots and released argument frame
for the actual assignment supplied by either linkage theorem. -/
def ScalarExecution (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (code : statement) (i : I) (ge : genv) (e : env) (le : temp_env)
    (xi : ExternalCalls) (f : function) (c : cont) (m : mem) : Prop :=
    let call := assignScalar size extras arg b ready ref admitCall accounted id tick
    let start := state.State f code c e le m
    Total xi ge start fun xs last =>
      (∃ final after, last = .State f .Sskip c e final after ∧
        PTree.get (tempId scope.length) final = some (scalarDatum d.kind (d.stored (out i))) ∧
        (∀ other, other ≠ tempId scope.length → PTree.get other final = PTree.get other le) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) ∧
      events xs = E0 ∧
      Budget start xs last (call.steps.val (size i)) (call.space.peak.val (size i))
        (call.space.retained.val (size i)) ∧
      extras.Holds ((unaryArgs size extras arg k).context ctx.store).store (size i) start xs last

/-- Execution of exactly the delivered caller code, for every matching
state. Only the first fresh temporary can change. -/
theorem scalar_implements (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (i : I) {ge e le} (xi : ExternalCalls) (f : function) (c : cont) (m : mem)
    (link : Resolves ge e id (.Internal (deliverScalar b ready).val) [intType k] (scalarExprType d))
    (matched : IntegerMatches ((bindings i).inScope scope) le) :
    ScalarExecution size extras arg b ready ref admitCall accounted id tick
      (assignScalar size extras arg b ready ref admitCall accounted id tick).code i ge e le xi f c m := by
  unfold ScalarExecution
  intro call start
  apply Total.weaken (call.guarantees i xi ge f c e le m
    (scalar_entry size extras arg b ready ref admitCall accounted id tick link matched))
  rintro xs last ⟨⟨_,_,done,_,_,_,_,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost,extra⟩
  obtain ⟨first,rfl,_,_,unchanged⟩ := unary_eval size extras arg k ev
  rw [first] at tr
  exact ⟨⟨_,_,done,(PTree.gss _ _ _).trans (congrArg some returned),
    fun j ne => (PTree.gso _ _ ne).trans (unchanged j ne),same⟩,tr,cost,extra⟩

end

/-- Use the actual initial image when constructing caller storage.
All later allocations are distinct from the function block. -/
def initial (body : BodyFor ks r vs y) (id : ident) (layouts : program) :=
  (Genv.init_mem (Static.image (linked body id layouts))).get
    (Option.isSome_iff_exists.mpr (initialized body id layouts))

/-- Every stored integer return has a real linked frame and terminating
execution on all its declared inputs. The image here witnesses expression
entry. The return rule also works in a larger caller's actual memory. -/
theorem definition_correct (b : BodyFor ks r vs y)
    (ready : b.scalar.Prepared limits.forReturn)
    (id : ident) (layouts : program) :
    let image := linked b id layouts
    functionFor b = (deliverScalar b.scalar ready).val ∧
    (definition b ready).Executable ∧ Nonempty I ∧ CExpr.ResourceProof limits b.term.expr ∧
    limits.requiresCost ⟨(definition b ready).declaredTime⟩ ⟨(definition b ready).declaredMem⟩ ∧
    (∀ n t m, (definition b ready).usage n t m ↔
      t = (definition b ready).declaredTime n ∧ m = (definition b ready).declaredMem n) ∧
    (∃ m, Genv.init_mem (Static.image image) = some m) ∧
    Resolves (globalenv image) empty_env id (.Internal (functionFor b)) (ks.map intType) (intType r) ∧
    ∀ i xi m n, Returns standard (costsFor (parameterBytes ks)) n xi (globalenv image)
      (.Internal (functionFor b)) (actuals (bindingsFor (vs i) 0)) m
      (fun tr v after => tr = E0 ∧ v = intValue r (y i) ∧ InRange r (y i) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  intro image
  have cert := (deliverScalar b.scalar ready).property
  obtain ⟨init,resolved⟩ := cert.installed id layouts
  refine ⟨rfl,cert.executable,cert.domain,cert.resources,cert.accepted,cert.usage,init,resolved,?_⟩
  intro i xi m n k cont
  apply Total.weaken (cert.returns i xi (globalenv image) m n k cont)
  rintro xs last ⟨⟨v,after,done,quiet,rep,_,same⟩,bound⟩
  exact ⟨⟨v,after,done,quiet,rep.2.1,rep.1,same⟩,bound⟩

theorem Prepared.covered (h : Prepared ctx tree bindings x callee body) (id : ident)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    (h.assign size extras id tick).Covered := by
  let layouts : program := ⟨[],[],id,[],PTree.empty _,rfl⟩
  obtain ⟨m,_⟩ := initialized body id layouts
  exact ⟨h.arg.domain,fun i => ⟨Main.noProviders,globalenv (linked body id layouts),empty_env,_,m,
    resolves body layouts (PTree.gempty _ _),(bindings i).initialized scope⟩⟩

/-- Two uses of the same slot must select the same symbol, and different
slots must select distinct symbols. This is independent of the call bodies. -/
def pairedSymbols (a b : Nat) (u v : ident) (slot : Nat) :=
  if slot = a then some u else symbols b v slot

theorem paired {a b : Nat} {u v : ident} (same : a = b ↔ u = v) :
    MapsSlot (pairedSymbols a b u v) a u ∧ MapsSlot (pairedSymbols a b u v) b v := by
  refine ⟨⟨ite_eq_left rfl,?_⟩,⟨?_,?_⟩⟩
  · intro slot h
    unfold pairedSymbols at h
    split at h
    · assumption
    unfold symbols at h
    split at h
    · next e => exact e.trans (same.mpr (Option.some.inj h).symm).symm
    contradiction
  · unfold pairedSymbols
    split
    · next e => exact congrArg some (same.mp e.symm)
    exact (named _ _).1
  · intro slot h
    unfold pairedSymbols at h
    split at h
    · next e => exact e.trans (same.mpr (Option.some.inj h))
    exact (named _ _).2 _ h

end LeanC.Native.IntegerCall
