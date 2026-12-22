import LeanC.OperationSequence
import LeanC.ControlConstruction
import LeanC.CallUsage

/-- A parameter scope inherits every resource and obligation of the
calling context, including its source model for additional charges. -/
def LeanC.ScopedDraft.forParameters {scope : List Type} (ctx : LeanC.ScopedDraft scope)
    (ts : List Type) : LeanC.ScopedDraft ts :=
  ⟨ctx.pool,ctx.rs,ctx.store,ctx.requiresCost,ctx.requiresResources,ctx.coversCall⟩

namespace LeanC.Clight

def CheckedScalarExpr.parameter {I : Type u} {ds : List ScalarDecl}
    (args : I → ScalarDecl.Arguments ds) (j : Fin ds.length) :
    ScalarDecl.Body ds (ds.get j) args (fun i => (ds.get j).inputValue (args i j)) :=
  ⟨.parameter j rfl (by
    change (ds.map ScalarDecl.type)[j.val]? = some _
    rw [List.getElem?_map,List.getElem?_eq_getElem j.isLt]
    rfl),fun _ => .parameter j rfl⟩

namespace CheckedScalarExpr
variable {I : Type u} {ts : List Type} {env : I → IntegerBindings}
    {ds : List ScalarDecl} {args : I → ScalarDecl.Arguments ds}
    {d : ScalarDecl} {out : I → d.Value}
    (b : CheckedScalarExpr (ScopedDraft ts) env d out .x86_64 ds args)

theorem prepareReturnConstant [Nonempty I] :
    b.Prepared (CExpr.constantLimits ts).forReturn :=
  ⟨b.prepareConstant.resources.constantReturn,inferInstance⟩

/-- Source admission for the complete activation, under any resource
model selected in the parameter context. -/
theorem return_iff (ctx : ScopedDraft ts) :
    b.Prepared ctx.forReturn ↔ Nonempty I ∧ CExpr.ResourceProof ctx b.term.expr ∧
      ctx.requiresCost ⟨CFunc.returnWork b.term.expr⟩ ⟨CFunc.returnCells b.term.expr⟩ ∧
      ctx.requiresResources (SourceCosts.activation (b.term.expr.operationCharges none) ts.length) :=
  ⟨fun h => ⟨h.domain,(CExpr.ResourceProof.return_iff _ _).mp h.resources⟩,
    fun h => ⟨(CExpr.ResourceProof.return_iff _ _).mpr h.2,h.1⟩⟩

/-- Exact thresholds for constructing the return, including the work of
returning and the live slots, even if the expression alone is cheaper. -/
theorem return_fits_iff (work cells : Nat) :
    b.Prepared ((ScopedDraft.empty ts).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).forReturn ↔
      Nonempty I ∧ exprTimeFn b.term.expr 0 + 1 ≤ work ∧ ts.length ≤ cells := by
  constructor
  · intro ready
    obtain ⟨_,_,⟨_,full⟩,_⟩ := (b.return_iff _).mp ready
    have ⟨time,space⟩ := full 0
    change exprMemFn b.term.expr 0 + ts.length ≤ cells at space
    rw [(b.term.scalarCost 0).2.1,Nat.zero_add] at space
    exact ⟨ready.domain,time,space⟩
  · rintro ⟨domain,time,space⟩
    refine ⟨.derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨⟨trivial,?_⟩,trivial,?_⟩),domain⟩
    · intro n
      change exprTimeFn _ n ≤ work ∧ exprMemFn _ n ≤ cells
      rw [(b.term.scalarCost n).1,(b.term.scalarCost n).2.1]
      exact ⟨Nat.le_of_succ_le time,Nat.zero_le _⟩
    · intro n
      change exprTimeFn b.term.expr n + 1 ≤ work ∧ exprMemFn b.term.expr n + ts.length ≤ cells
      rw [(b.term.scalarCost n).1,(b.term.scalarCost n).2.1,Nat.zero_add]
      exact ⟨time,space⟩

theorem return_costs (n : Nat) :
    CFunc.returnWork b.term.expr n = exprTimeFn b.term.expr 0 + 1 ∧
    CFunc.returnCells b.term.expr n = ts.length ∧
    ∀ t m, (∃ x y, b.term.expr.usage n x y ∧ t = x + 1 ∧ m = y + ts.length) ↔
      t = exprTimeFn b.term.expr 0 + 1 ∧ m = ts.length := by
  refine ⟨congrArg Nat.succ (b.term.scalarCost n).1,?_,?_⟩
  · change exprMemFn b.term.expr n + ts.length = _
    rw [(b.term.scalarCost n).2.1,Nat.zero_add]
  intro t m
  simp only [(b.term.scalarCost n).2.2]
  constructor
  · rintro ⟨_,_,⟨rfl,rfl⟩,rfl,rfl⟩
    exact ⟨rfl,Nat.zero_add _⟩
  rintro ⟨rfl,rfl⟩
  exact ⟨_,_,⟨rfl,rfl⟩,rfl,(Nat.zero_add _).symm⟩

end CheckedScalarExpr
end LeanC.Clight

namespace LeanC.Native.IntegerCall
open LeanC.Clight LeanC.Clight.IntegerModel

variable {I : Type u} {scope : List Type} {sz : CIntSize} {sg : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    {k r : IntKind} {x y : I → Int} {bindings : I → IntegerBindings}

/-- Recover the fixed-width representations from the existing parameter
witnesses, including parameters never read in the body. A missing witness
cannot be silently dropped from the signature. -/
def declaredKinds {ts : List Type} (params : CVarScope ts) : Option (List IntKind) :=
  CVarScope.inductionOnMembers (motive := fun {_} _ => Option (List IntKind))
    (some []) (fun _ w _ tail => do
      let kind ← w.integer
      let rest ← tail
      return IntKind.ofCType kind.val.1 kind.val.2 :: rest) params

theorem declared_parameters (ks : List IntKind) :
    declaredKinds (parameters ks) = some ks := by
  induction ks with
  | nil => rfl
  | cons k ks ih =>
    change (do
      let rest ← declaredKinds (parameters ks)
      pure (IntKind.ofCType k.size k.signed :: rest)) = _
    rw [ih]
    cases k <;> rfl

theorem parameters_injective {ks js : List IntKind} (same : HEq (parameters ks) (parameters js))
    (scope : parameterTypes ks = parameterTypes js) : ks = js := by
  have agree : ∀ {s t : List Type} {a : CVarScope s} {b : CVarScope t},
      s = t → HEq a b → declaredKinds a = declaredKinds b := by
    intro s t a b eq heq
    subst t
    rw [eq_of_heq heq]
  exact Option.some.inj ((declared_parameters ks).symm.trans
    ((agree scope same).trans (declared_parameters js)))

/-- The checked expression in the prototype's own parameter scope. -/
abbrev BodyFor (ks : List IntKind) (r : IntKind) (vs : I → ParamValues ks) (y : I → Int) :=
  CheckedInteger (ScopedDraft (parameterTypes ks)) (fun i => lookup (vs i) 0) (.fixed r) y

variable {ks : List IntKind} {vs : I → ParamValues ks} {limits : ScopedDraft (parameterTypes ks)}

theorem lookup_at (vals : ParamValues ks) (j : Fin ks.length) (start : Nat) :
    lookup vals start (start + j.val) = some (ks.get j,(vals j).val) := by
  induction ks generalizing start with
  | nil => exact Fin.elim0 j
  | cons k ks ih =>
    cases j using Fin.cases with
    | zero => simp only [lookup,Fin.val_zero,Nat.add_zero,ite_true]; rfl
    | succ j =>
      have ne : start + j.succ.val ≠ start := by simp
      simp only [lookup,ite_eq_right ne]
      rw [show start + j.succ.val = start + 1 + j.val by simp [Nat.add_assoc,Nat.add_comm 1]]
      exact ih (fun i => vals i.succ) j _

/-- Reuse the declared slot and its initialization at any parameter position. -/
def argument (vs : I → ParamValues ks) (j : Fin ks.length) :
    BodyFor ks (ks.get j) vs (fun i => (vs i j).val) :=
  .temp _ ⟨j.val, by
    change (parameterTypes ks)[j.val]? = some _
    simp only [parameterTypes,List.getElem?_map,List.getElem?_eq_getElem j.isLt,Option.map_some]
    rfl⟩ (fun i => by
      have h := lookup_at (vs i) j 0
      rw [Nat.zero_add] at h
      exact h)
    (fun i => (vs i j).property)

variable {d : ScalarDecl} {out : I → d.Value}

def scalarDefinition (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :=
  mkFuncWithBody (CFunctionType.mk : CFunctionType (parameters ks) false d.type) (.scalar ready)

namespace PreparedReturn
variable {K : Type} {decl : K → ScalarDecl} {keys : List K}
    {values : I → (j : Fin keys.length) → (decl (keys.get j)).Input}
    {term : CExpr (ScopedDraft (keys.map fun k => (decl k).type)) d.type}


/-- Recover the exact function from the source admission used by an
application. No other body with the same signature can be substituted. -/
def definition (source : PreparedReturn decl keys values d out term) : CFunc.{u} := by
  cases source with
  | integer b h => exact scalarDefinition b h
  | scalar b h => exact .withParameters b h

theorem executable (p : PreparedReturn decl keys values d out term) : p.definition.Executable := by
  cases p with
  | integer => exact .defined
  | scalar => exact .parameters

theorem contract (p : PreparedReturn decl keys values d out term) :
    p.definition.signature = CFunctionType (CVarScope.ofScalars decl keys) false d.type ∧
    p.definition.declaredTime = CFunc.returnWork term ∧
    p.definition.declaredMem = CFunc.returnCells term ∧
    p.definition.sourceCharges = some (α := Nat → SourceCosts) (fun _ =>
      SourceCosts.activation (term.operationCharges none) (keys.map fun k => (decl k).type).length) := by
  cases p <;> exact ⟨rfl,rfl,rfl,rfl⟩

end PreparedReturn

theorem scalar_admitted (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :
    (scalarDefinition b ready).Executable ∧ Nonempty I ∧ CExpr.ResourceProof limits b.term.expr ∧
    limits.requiresCost ⟨(scalarDefinition b ready).declaredTime⟩
      ⟨(scalarDefinition b ready).declaredMem⟩ ∧
    limits.requiresResources (SourceCosts.activation (b.term.expr.operationCharges none)
      (parameterTypes ks).length) :=
  ⟨.defined,(CFunc.Body.scalar ready).admitted⟩

/-- A single return of a fixed scalar tree has constant work and storage
for any fixed parameter list. Neither witness needs a target program. -/
theorem prepareScalarConstant [Nonempty I] (b : ScalarBodyFor ks d vs out) :
    b.Prepared (CExpr.constantLimits (parameterTypes ks)).forReturn :=
  b.prepareReturnConstant

/-- Exact thresholds for constructing the return, including the work of
returning and the live slots, even if the expression alone is cheaper. -/
theorem scalar_fits_iff (b : ScalarBodyFor ks d vs out) (work cells : Nat) :
    b.Prepared ((ScopedDraft.empty (parameterTypes ks)).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).forReturn ↔
      Nonempty I ∧ exprTimeFn b.term.expr 0 + 1 ≤ work ∧ ks.length ≤ cells := by
  rw [← show (parameterTypes ks).length = ks.length from List.length_map _]
  exact b.return_fits_iff work cells

theorem scalar_costs (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) (n : Nat) :
    let f := scalarDefinition b ready
    f.declaredTime n = exprTimeFn b.term.expr 0 + 1 ∧ f.declaredMem n = ks.length ∧
      ∀ t m, f.usage n t m ↔ t = exprTimeFn b.term.expr 0 + 1 ∧ m = ks.length := by
  rw [← show (parameterTypes ks).length = ks.length from List.length_map _]
  exact b.return_costs n

def definition (b : BodyFor ks r vs y)
    (ready : b.scalar.Prepared limits.forReturn) :=
  scalarDefinition b.scalar ready

theorem defined (b : BodyFor ks r vs y)
    (ready : b.scalar.Prepared limits.forReturn) :
    (definition b ready).Executable := .defined

theorem costs (b : BodyFor ks r vs y)
    (ready : b.scalar.Prepared limits.forReturn) (n : Nat) :
    (definition b ready).declaredTime n = exprTimeFn b.term.expr 0 + 1 ∧
    (definition b ready).declaredMem n = ks.length := by
  have h := scalar_costs b.scalar ready n
  exact ⟨h.1,h.2.1⟩

/-- This also characterizes the actual source usage relation. Body work
is exact, return adds one unit and each parameter occupies a live cell. -/
theorem usage_exact (b : BodyFor ks r vs y)
    (ready : b.scalar.Prepared limits.forReturn) (n t m : Nat) :
    (definition b ready).usage n t m ↔
      t = exprTimeFn b.term.expr 0 + 1 ∧ m = ks.length := by
  exact (scalar_costs b.scalar ready n).2.2 t m

/-- A single parameter, whose value is the conversion of the actual argument.
The existing integer derivation establishes definedness on the caller's domain. -/
abbrev Body (k r : IntKind) (x y : I → Int) :=
  BodyFor [k] r (fun i => singleton k (x i)) y

abbrev Callee (scope : List Type) (k r : IntKind) :=
  CVarRef (ScopedDraft scope) (CFunctionType (params k) false (IntegerDecl.fixed r).type)

def prototype (k r : IntKind) : CFunctionType (params k) false (IntegerDecl.fixed r).type := .mk

def contract (body : Body k r x y) : CFunc :=
  measureFunc (prototype k r) body.term.expr (CFunc.returnWork body.term.expr)
    (CFunc.returnCells body.term.expr) ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_succ _⟩

def invoke (callee : IntegerCall.Callee scope k r) (a : CExpr (ScopedDraft scope) (CIntType sz sg)) (body : Body k r x y) :=
  (contract body).invoke callee rfl (terms k a)

/-- The argument can itself allocate scratch space or call functions.
The callee activation reuses the scratch space after argument evaluation.
Only this fixed expression body is independent of its own size measure. -/
theorem argumentCharges (a : CExpr (ScopedDraft scope) (CIntType sz sg))
    (callee : Callee scope k r) (body : Body k r x y) (n m : Nat) :
    exprTimeFn (invoke callee a body) n = exprTimeFn a n + 1 + (exprTimeFn body.term.expr m + 1) + 1 ∧
    exprMemFn (invoke callee a body) n = max (exprMemFn a n) 1 := by
  change (exprTimeFn a n + 1 + 0) + (exprTimeFn body.term.expr n + 1) + 1 = _ ∧
    max (exprMemFn a n) (exprMemFn body.term.expr n + 1) = _
  rw [(body.term.scalarCost n).1,(body.term.scalarCost m).1,(body.term.scalarCost n).2.1]
  exact ⟨rfl,rfl⟩

theorem fixedInvocation (callee : Callee scope k r) (body : Body k r x y)
    (fixed : ∀ n, exprTimeFn a n = exprTimeFn a 0 ∧ exprMemFn a n = 0) :
    CExpr.ResourceProof (CExpr.constantLimits scope) (invoke callee a body) := by
  refine CExpr.fixedResources fun n => ?_
  rw [(argumentCharges a callee body n 0).1,(argumentCharges a callee body 0 0).1,(fixed n).1,
    (argumentCharges a callee body n 0).2,(argumentCharges a callee body 0 0).2,(fixed n).2,(fixed 0).2]
  exact ⟨rfl,rfl⟩

theorem charges (tree : Control a) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) (n m : Nat) :
    exprTimeFn (invoke callee a body) n = exprTimeFn a n + 1 + (exprTimeFn body.term.expr m + 1) + 1 ∧
    exprMemFn (invoke callee a body) n = 1 := by
  obtain ⟨time,cells⟩ := argumentCharges a callee body n m
  rw [(tree.constant n).2] at cells
  exact ⟨time,cells⟩

structure Prepared (ctx : ScopedDraft scope) (tree : Control a)
    (bindings : I → IntegerBindings) (x : I → Int) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  arg : Control.Prepared ctx tree bindings x
  resources : CExpr.ResourceProof ctx (invoke callee a body)
  accounted : (contract body).Accounted ctx callee.toNat

namespace Prepared
variable {ctx : ScopedDraft scope} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

/-- The full call was admitted in the caller's actual context. Its pure
callee also has a constant bound in the parameter scope. -/
theorem bodyReady (h : Prepared ctx tree bindings x callee body) :
    body.scalar.Prepared (CExpr.constantLimits (parameterTypes [k])).forReturn := by
  letI := h.arg.domain
  exact prepareScalarConstant body.scalar

def implementation (h : Prepared ctx tree bindings x callee body) :=
  definition body h.bodyReady

theorem implementation_exact (h : Prepared ctx tree bindings x callee body) :
    h.implementation.Executable ∧
    h.implementation.invoke callee rfl (terms k a) = invoke callee a body ∧
    CExpr.ResourceProof ctx (h.implementation.invoke callee rfl (terms k a)) :=
  ⟨.defined,rfl,h.resources⟩

end Prepared

theorem prepare {ctx : ScopedDraft scope} (arg : Control.Prepared ctx tree bindings x)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y)
    (resources : CExpr.ResourceProof ctx (invoke callee a body) := by exact sourceResources)
    (accounted : (contract body).Accounted ctx callee.toNat := by exact sourceCosts) :
    Prepared ctx tree bindings x callee body := ⟨arg,resources,accounted⟩

theorem prepareConstant [Nonempty I] (tree : Control a)
    (run : ∀ i, ∃ tests, Control.EvalIn (bindings i) tree (x i) tests)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) tree bindings x callee body := by
  exact ⟨tree.prepareConstant run,fixedInvocation callee body tree.constant,fun _ => True.intro⟩

end LeanC.Native.IntegerCall
