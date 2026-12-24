import LeanC.Contract.Continuation
import LeanC.Context
import LeanC.Expr
import LeanC.CostSpec
import LeanC.FloatControl
import LeanC.StaticSource
import LeanC.BinaryInteger

/-!
A function body has no identifier. Its position in the enclosing context
identifies the declaration. A call carries a CVarRef at the prototype
and the callee's declared resource bounds. This avoids embedding the
function body recursively in its own expression syntax.
-/

namespace LeanC
universe v

/-- Collect explicit call nodes and their declared cost functions from a
stored body. Typed invocations retain every argument. -/
def exprCalls {Γ : Type v} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → List CallSite
  | .lit _ _ => []
  | .var _ => []
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ e => exprCalls e
  | @CExpr.binop _ _ _ _ _ _ _ _ _ _ l r | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ l r
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ l r _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ l _ r => exprCalls l ++ exprCalls r
  | @CExpr.cast _ _ _ _ _ _ e _ => exprCalls e
  | @CExpr.deref _ _ _ _ _ e => exprCalls e
  | @CExpr.addr _ _ _ _ _ _ _ _ => []
  | @CExpr.index _ _ _ _ _ _ _ _ base _ _ => exprCalls base
  | @CExpr.field _ _ _ _ _ _ _ base _ _ _ _ => exprCalls base
  | .tern g t e => exprCalls g ++ exprCalls t ++ exprCalls e
  | @CExpr.invoke _ _ _ _ ts params callee args dt dm =>
    { slot := callee.toNat, signature := CFunctionType params false α,
      declaredTime := dt, declaredMem := dm } ::
      (List.ofFn fun i => @exprCalls Γ _ (ts.get i) (params.witnessAt i) (args i)).flatten

/-- Every call collected from an expression, including a nested operand,
references the indicated type in the original scope. -/
theorem exprCalls_declared {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (e : CExpr Γ α) {site : CallSite} (found : site ∈ exprCalls e) :
    (CContext.bindings Γ)[site.slot]? = some site.signature := by
  induction e <;> simp only [exprCalls, List.not_mem_nil, List.mem_append, List.mem_cons] at found
  case invoke callee args dt dm ih =>
    rcases found with rfl | inner
    · exact callee.declared
    obtain ⟨calls,entry,member⟩ := List.mem_flatten.mp inner
    obtain ⟨i,rfl⟩ := List.mem_ofFn.mp entry
    exact ih i member
  case tern g t f ig it' ie => exact found.elim (fun h => h.elim ig it') ie
  case binop il ir | shift il ir | ptrAdd il ir | indexAt il ir => exact found.elim il ir
  all_goals first | contradiction | solve_by_elim

section
variable {Γ : Type v} [CContext Γ]

/-- Changing only the price of calls cannot change a call-free body's
charge. Use the registry traversal to discharge the premise. -/
theorem CExpr.resource_no_calls {R : Type} [CResourceType R] [CResource R]
    (p : SourceCharges R) (calls : List Type → CallSite → R)
    {α : Type} [IsCType α] (a : CExpr Γ α) (none : exprCalls a = []) :
    a.resource (localCharge {p with invoke := calls}) = a.resource (localCharge p) := by
  induction a <;> simp only [exprCalls,List.append_eq_nil_iff] at none
  case invoke => contradiction
  case tern _ _ _ g y n =>
    rw [resource,resource,g none.1.1,y none.1.2,n none.2]
  case binop l r | shift l r | ptrAdd l r | indexAt l r =>
    rw [resource,resource,l none.1,r none.2]
    rfl
  all_goals first | rfl | (rename_i ih; rw [resource,resource,ih none]; rfl)

private theorem neither {a b : List CallSite} (l : a = []) (r : b = []) : a ++ b = [] :=
  by rw [l,r]; rfl

open Clight

set_option maxHeartbeats 800000 in
theorem Clight.IntegerTerm.no_calls (a : IntegerTerm Γ d) : exprCalls a.expr = [] := by
  induction a with
  | literal | character | temp => rfl
  | @cast _ src _ ih => cases src <;> exact ih
  | ring op k _ _ _ l r | division op k _ _ _ l r | bitwise op k _ _ _ l r
  | shift op k _ _ _ _ l r =>
    cases k <;> try contradiction
    all_goals cases op <;> exact neither l r
  | compare op _ _ _ _ l r => cases op <;> exact neither l r
  | unary op k _ _ ih =>
    cases k <;> try contradiction
    all_goals cases op <;> exact ih

theorem Clight.ScalarTerm.no_calls {ds} (a : ScalarTerm Γ ds d) : exprCalls a.expr = [] := by
  induction a with
  | parameter => rfl
  | integer a => exact a.no_calls
  | floating a =>
    cases a with
    | literal => rfl
    | fromInteger i => exact i.no_calls
  | floatDivide _ _ l r => exact neither l r
  | floatRing op _ _ l r | floatCompare op _ _ l r => cases op <;> exact neither l r
  | floatNeg _ ih | floatNot _ ih | intCast _ _ ih | floatCast _ _ ih
  | fromInteger _ _ ih | fromFloat _ _ ih => exact ih

end

/-- Collect slots of calls occurring inside typed arguments. -/
def exprNested {Γ : Type v} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → List Nat
  | .lit _ _ => []
  | .var _ => []
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ e => exprNested e
  | @CExpr.binop _ _ _ _ _ _ _ _ _ _ l r | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ l r
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ l r _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ l _ r => exprNested l ++ exprNested r
  | @CExpr.cast _ _ _ _ _ _ e _ => exprNested e
  | @CExpr.deref _ _ _ _ _ e => exprNested e
  | @CExpr.addr _ _ _ _ _ _ _ _ => []
  | @CExpr.index _ _ _ _ _ _ _ _ base _ _ => exprNested base
  | @CExpr.field _ _ _ _ _ _ _ base _ _ _ _ => exprNested base
  | .tern g t e => exprNested g ++ exprNested t ++ exprNested e
  | @CExpr.invoke _ _ _ _ ts params _ args _ _ =>
    (List.ofFn fun i => @exprCalls Γ _ (ts.get i) (params.witnessAt i) (args i)).flatten.map CallSite.slot

open Clight

/-- A returning function charges the expression and the return. Parameter
slots stay live while evaluating the body. Caller dispatch is charged by
the invocation. These are source cells, independent of the frame byte count. -/
def CFunc.returnWork {ts : List Type} {α : Type} [IsCType α]
    (body : CExpr (ScopedDraft ts) α) := (returnTime (exprTimeCost body)).val

def CFunc.returnCells {ts : List Type} {α : Type} [IsCType α]
    (body : CExpr (ScopedDraft ts) α) (n : Nat) := exprMemFn body n + ts.length

/-- In a parameter-only body the scope determines the arity. -/
@[instance_reducible] def ScopedDraft.forReturn {ts : List Type} (ctx : ScopedDraft ts) : ScopedDraft ts :=
  ctx.forActivation ts.length

theorem CExpr.ResourceProof.return_iff {ts : List Type} {α : Type} [IsCType α]
    (ctx : ScopedDraft ts) (body : CExpr (ScopedDraft ts) α) :
    ResourceProof ctx.forReturn body ↔ ResourceProof ctx body ∧
      ctx.requiresCost ⟨CFunc.returnWork body⟩ ⟨CFunc.returnCells body⟩ ∧
      ctx.requiresResources (SourceCosts.activation (body.operationCharges none) ts.length) := by
  constructor
  · intro h
    obtain ⟨base,full⟩ := (ScopedDraft.standardAdmits_iff _ _).mp h.accepted
    exact ⟨.derive ((ScopedDraft.standardAdmits_iff _ _).mpr base) h.additional.1,full,h.additional.2⟩
  · rintro ⟨h,full,ext⟩
    exact .derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨(ScopedDraft.standardAdmits_iff _ _).mp h.accepted,full⟩) ⟨h.additional,ext⟩

theorem CExpr.ResourceProof.return_paths {ts : List Type} {α : Type} [IsCType α]
    {e : CExpr (ScopedDraft ts) α} {ctx : ScopedDraft ts}
    {R : Type} [CResourceType R] [CResource R]
    {prices : SourceCharges R} {law : SourceLaw R} {limit : R}
    (h : ResourceProof (ctx.limiting prices law limit).forReturn e) :
    (CResource.seqCombine (operationPaths law prices e none)
      (.single (prices.returning ts.length))).Fits limit :=
  ((operationPaths_fits law prices).seq (Paths.single_fits _)).weaken h.additional.2.2

/-- A constant work and memory bound already covers the expression.
The return adds one unit and a fixed number of live parameters.
This rule applies only to the standard constant limits. -/
theorem CExpr.ResourceProof.constantReturn {ts : List Type} {α : Type} [IsCType α]
    {e : CExpr (ScopedDraft ts) α} (h : ResourceProof (constantLimits ts) e) :
    ResourceProof (constantLimits ts).forReturn e := by
  have base := (ScopedDraft.standardAdmits_iff _ _).mp h.accepted
  apply (return_iff _ _).mpr
  refine ⟨h,⟨⟨trivial,returnTime_in_o1 (e := exprTimeCost e) base.1.2⟩,?_⟩,trivial⟩
  obtain ⟨c,n,bound⟩ : BigO (exprMemFn e) g1 := base.2
  refine ⟨c + ts.length,n,fun x large => ?_⟩
  change exprMemFn e x + ts.length ≤ (c + ts.length) * Nat.max (g1 x) 1
  simpa only [g1,Nat.max_self,Nat.mul_one] using
    Nat.add_le_add_right (bound x large) ts.length

/-- The original expression is the index. The prototype's parameter list
determines its scope. Store the source construction so that the target
library can lower exactly that term without reconstructing it from a proof. -/
inductive CFunc.Body (scope : List Type) :
    {α : Type} → [IsCType α] → CExpr (ScopedDraft scope) α → Type (max 2 (v+1)) where
  | integer {I : Type v} {ctx : ScopedDraft scope} {sz sg}
      {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
      {env : I → IntegerBindings} {result : I → Int} {tree : Native.Control a}
      (ready : Native.Control.Prepared ctx.forReturn tree env result) : Body scope a
  | floating {I : Type v} {ctx : ScopedDraft scope} {fmt : BinaryFloatFormat}
      {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
      {env : I → IntegerBindings} {result : I → FloatModel.FloatObservation}
      {tree : FloatControl fmt a} (ready : FloatControl.Prepared ctx.forReturn tree env result) : Body scope a
  | scalar {I : Type v} {ctx : ScopedDraft scope} {d : ScalarDecl}
      {env : I → IntegerBindings} {result : I → d.Value}
      {a : CheckedScalarExpr (ScopedDraft scope) env d result .x86_64}
      (ready : a.Prepared ctx.forReturn) : Body scope a.term.expr

/-- Signed arithmetic uses the same control leaf as its standalone assignment. -/
def CFunc.Body.signed {I : Type v} {scope : List Type} {ctx : ScopedDraft scope}
    {a : CExpr (ScopedDraft scope) CInt32Type}
    {env : I → I32Bindings (ScopedDraft scope)} {f : I → Int}
    (h : a.DefinedI32 ctx.forReturn env f) : CFunc.Body.{v} scope a := .integer h.control

namespace CFunc.Body
variable {scope : List Type} {α : Type} [IsCType α] {e : CExpr (ScopedDraft scope) α}

/-- Keep the input family and the actual context available after packaging. -/
def inputs (b : CFunc.Body.{v} scope e) : Type v :=
  match b with
  | .integer (I := I) _ => I
  | .floating (I := I) _ => I
  | .scalar (I := I) _ => I

def bindings (b : CFunc.Body scope e) : b.inputs → IntegerBindings := by
  cases b with
  | @integer _ _ _ _ _ env _ _ _ => exact env
  | @floating _ _ _ _ env _ _ _ => exact env
  | @scalar _ _ _ env _ _ _ => exact env


/-- Recover the result declaration and its value from the original
construction. The caller need not repeat a specification after registration. -/
def decl (b : CFunc.Body scope e) : ScalarDecl :=
  match b with
  | .integer (sz := sz) (sg := sg) _ => .integer (.fixed (.ofCType sz sg))
  | .floating (fmt := fmt) _ => .floating fmt
  | .scalar (d := d) _ => d

theorem decl_type (b : CFunc.Body scope e) : b.decl.type = α := by
  cases b with
  | @integer _ _ sz sg => cases sz <;> cases sg <;> rfl
  | floating | scalar => rfl

def value (b : CFunc.Body scope e) : b.inputs → b.decl.Value := by
  cases b with
  | @integer _ _ _ _ _ _ result _ _ => exact result
  | @floating _ _ _ _ _ result _ _ => exact result
  | @scalar _ _ _ _ result _ _ => exact result


@[instance_reducible] def context (b : CFunc.Body scope e) : ScopedDraft scope :=
  match b with
  | .integer (ctx := ctx) _ => ctx
  | .floating (ctx := ctx) _ => ctx
  | .scalar (ctx := ctx) _ => ctx

/-- The original context pays for the expression and for the whole
activation, regardless of which constructor introduced the body. -/
theorem admitted (b : CFunc.Body scope e) :
    Nonempty b.inputs ∧ CExpr.ResourceProof b.context e ∧
      b.context.requiresCost ⟨CFunc.returnWork e⟩ ⟨CFunc.returnCells e⟩ ∧
      b.context.requiresResources (SourceCosts.activation (e.operationCharges none) scope.length) := by
  cases b with
  | integer h | floating h | scalar h =>
    exact ⟨h.domain,(CExpr.ResourceProof.return_iff _ _).mp h.resources⟩

/-- Expose the existing source judgment independently of the promised
value. The environment may be supplied by a caller. -/
def Evaluates (b : CFunc.Body scope e) (env : IntegerBindings) : b.decl.Value → Prop :=
  match b with
  | .integer (tree := tree) _ => fun x => ∃ n, Native.Control.EvalIn env tree x n
  | .floating (tree := tree) _ => fun x => tree.Evaluates env x
  | .scalar (d := d) (a := a) _ => fun x => a.term.Evaluates .x86_64 env (d.observe x)

/-- The selected path charges only evaluated operands. The original
expression's resource bound still covers every possible path. -/
def pathCost (b : CFunc.Body scope e) (env : IntegerBindings) (n : Nat) : CExpr.Usage :=
  match b with
  | .integer (tree := tree) _ => tree.pathCost env n
  | .floating (tree := tree) _ => tree.pathCost env n
  | .scalar (a := a) _ => a.term.expr.usage n

theorem computes (b : CFunc.Body scope e) (i : b.inputs) :
    b.Evaluates (b.bindings i) (b.value i) := by
  cases b with
  | integer h => exact h.defined i
  | floating h => exact h.defined i
  | @scalar _ _ _ _ _ a _ => exact a.evaluates i

variable {b : CFunc.Body scope e} {env : IntegerBindings} {x y : b.decl.Value}

theorem Evaluates.unique (run : b.Evaluates env x) (other : b.Evaluates env y) : x = y := by
  cases b with
  | integer =>
    obtain ⟨_,left⟩ := run
    obtain ⟨_,right⟩ := other
    exact (left.unique right).1
  | floating => exact FloatControl.Evaluates.unique run other
  | @scalar _ _ d _ _ a _ =>
    have eq : d.observe x = d.observe y := ScalarTerm.EvaluatesIn.unique run other
    cases d <;> cases eq <;> rfl

theorem evaluates_iff (b : CFunc.Body scope e) (i : b.inputs) (v : b.decl.Value) :
    b.Evaluates (b.bindings i) v ↔ v = b.value i :=
  ⟨fun h => h.unique (b.computes i),by rintro rfl; exact b.computes i⟩

theorem pathCost_subset (b : CFunc.Body scope e) {n t m : Nat} (path : b.pathCost env n t m) :
    e.usage n t m := by
  cases b with
  | integer => exact Native.Control.pathCost_subset env n _ path
  | floating => exact FloatControl.pathCost_subset env n _ path
  | scalar => exact path

theorem Evaluates.exactPath (run : b.Evaluates env x) :
    ∃ work, ∀ n, b.pathCost env n = CExpr.Usage.exactCost work 0 := by
  cases b with
  | integer =>
    obtain ⟨_,actual⟩ := run
    exact actual.exactPath
  | floating => exact FloatControl.Evaluates.exactPath run
  | @scalar _ _ _ _ _ a _ => exact ⟨_,fun n => a.term.scalarCost.exact n⟩

/-- In the pure body family, expression work has an input-independent
upper bound and only parameters occupy source cells throughout a return. -/
theorem constant (b : CFunc.Body scope e) (n : Nat) :
    CFunc.returnWork e n = CFunc.returnWork e 0 ∧ CFunc.returnCells e n = scope.length := by
  have fixed : exprTimeFn e n = exprTimeFn e 0 ∧ exprMemFn e n = 0 := by
    cases b with
    | @integer _ _ _ _ _ _ _ tree _ => exact tree.constant n
    | @floating _ _ _ _ _ _ tree _ => exact tree.constant n
    | @scalar _ _ _ _ _ a _ => exact ⟨(a.term.scalarCost n).1,(a.term.scalarCost n).2.1⟩
  exact ⟨congrArg Nat.succ fixed.1,by rw [CFunc.returnCells,fixed.2,Nat.zero_add]⟩

end CFunc.Body

open Native.Static

namespace Native.Static
abbrev Copy.Signature := CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type

/-- Follow both operands of every assignment and the returned expression.
The same traversal computes registry obligations and nested slots. -/
def collect {A : Type u}
    (visit : {α : Type} → [IsCType α] → CExpr DraftCtx α → List A)
    {lit : CheckedStaticLiteral} {update observe} (body : Returning lit update observe) : List A :=
  body.action.fold (fun op =>
    let a := op.assignment
    @visit a.type a.decl a.dest ++ @visit a.type a.decl a.rhs) List.append ++ visit body.result.expression

end Native.Static

/-- A call through the existing typed global slot. The enclosing derivation
supplies the actual callee's standard bounds. -/
def CFunc.Body.callAt {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    (body : CFunc.Body [] term) {globals : List Type}
    (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type))
    (dt dm : Nat → Nat) : CExpr (ScopedDraft globals) body.decl.type :=
  .invoke ref (fun i => Fin.elim0 i) dt dm

/-- This activation contains exactly one call, with no argument expressions.
Use the price derived from its definition in every new model. -/
private def CFunc.Body.callCharges {globals : List Type} {α : Type} [IsCType α]
    (call : CExpr (ScopedDraft globals) α) (cost : SourceCosts) : SourceCosts :=
  fun prices => SourceCosts.activation (call.operationCharges none) 0
    {prices with invoke := fun _ _ => cost prices}

/-- Evidence for a finite sequence of direct returns. The indices determine
the contract of the current definition. Each link uses the previous contract
and proves the obligations of its own source context before it can be stored. -/
inductive CFunc.Body.Chain {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    (body : CFunc.Body.{v} [] term) : Nat → (Nat → Nat) → (Nat → Nat) → SourceCosts → Type 2 where
  | base : Chain body 0 (CFunc.returnWork term) (CFunc.returnCells term)
      (SourceCosts.activation (term.operationCharges none) 0)
  | push {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts} (prior : Chain body n dt dm (@cost))
      {globals : List Type} (ctx : ScopedDraft globals)
      (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type))
      (resources : CExpr.ResourceProof (ctx.forActivation 0) (body.callAt ref dt dm))
      (accounted : ctx.coversCall globals
        ⟨ref.toNat,CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false α,dt,dm⟩ cost) :
      Chain body (n+1) (CFunc.returnWork (body.callAt ref dt dm)) (exprMemFn (body.callAt ref dt dm))
        (CFunc.Body.callCharges (body.callAt ref dt dm) cost)

open Clight.IntegerModel Native.Resource

/-- Recover the complete typed scope from the scalar declarations,
including positions whose values the expression never reads. -/
def CVarScope.ofScalars {K : Type} (decl : K → ScalarDecl) :
    (ks : List K) → CVarScope (ks.map fun k => (decl k).type)
  | [] => .nil
  | k :: ks => .cons (decl k).type (ofScalars decl ks)

namespace Clight

/-- Parameter types are the existing declarations in positional order.
Keep unused members in both the prototype and the live cell bound. -/
def ScalarDecl.parameters (ds : List ScalarDecl) : CVarScope (ds.map ScalarDecl.type) :=
  CVarScope.ofScalars id ds

/-- A scalar return with the actual parameter list as its only source of
inputs. No temporary bindings can be assumed in the caller's frame. -/
abbrev ScalarDecl.Body {I : Type u} (ds : List ScalarDecl) (d : ScalarDecl)
    (args : I → ScalarDecl.Arguments ds) (out : I → d.Value) :=
  CheckedScalarExpr (ScopedDraft (ds.map ScalarDecl.type)) (fun _ => fun _ => none)
    d out .x86_64 ds args

end Clight

namespace Native.IntegerCall
variable {I : Type v} {scope : List Type} {sz : CIntSize} {sg : Bool}

def fixedDecl (k : IntKind) := ScalarDecl.integer (.fixed k)

/-- Each argument is indexed by its existing declaration and carries the
range proof for the converted value passed at that position. -/
abbrev ParamValues (ks : List IntKind) :=
  (j : Fin ks.length) → {v : Int // InRange (ks.get j) v}

abbrev parameterTypes (ks : List IntKind) := ks.map fun k => (IntegerDecl.fixed k).type

def parameters (ks : List IntKind) : CVarScope (parameterTypes ks) :=
  CVarScope.ofScalars fixedDecl ks

def lookup : {ks : List IntKind} → ParamValues ks → Nat → IntegerBindings
  | [], _, _ => fun _ => none
  | k :: ks, vs, start => fun j =>
    if j = start then some (k,(vs ⟨0,by simp⟩).val)
    else lookup (ks := ks) (fun i => vs i.succ) (start + 1) j

/-- The existing scalar judgment, with the same parameter declarations
and bindings as the integer fragment. The result may have any scalar type. -/
abbrev ScalarBodyFor (ks : List IntKind) (d : ScalarDecl) (vs : I → ParamValues ks) (out : I → d.Value) :=
  CheckedScalarExpr (ScopedDraft (parameterTypes ks)) (fun i => lookup (vs i) 0) d out .x86_64

def singleton (k : IntKind) (z : Int) : ParamValues [k]
  | ⟨0,_⟩ => ⟨convertInt k z,convert_range k z⟩

abbrev params (k : IntKind) := CVarScope.cons (IntegerDecl.fixed k).type .nil

def terms (k : IntKind) (a : CExpr (ScopedDraft scope) (CIntType sz sg))
    (i : Fin [(IntegerDecl.fixed k).type].length) :
    @CExpr (ScopedDraft scope) _ ([(IntegerDecl.fixed k).type].get i) ((params k).witnessAt i) :=
  match i with
  | ⟨0,_⟩ => (.cast a (.integer k.size k.signed) : CExpr (ScopedDraft scope) (CIntType k.size k.signed))

/-- Both ways of binding a prototype carry the existing checked body
and its source admission. The indices tie the converted tuple, result
and exact expression to that body before a caller can use it. -/
inductive PreparedReturn : {K : Type} → (decl : K → ScalarDecl) → (ks : List K) →
    {J : Type v} → (J → (j : Fin ks.length) → (decl (ks.get j)).Input) →
    (d : ScalarDecl) → (J → d.Value) →
    CExpr (ScopedDraft (ks.map fun k => (decl k).type)) d.type → Type (max 2 (v+1)) where
  | integer {ks : List IntKind} {J : Type v} {vs : J → ParamValues ks} {d : ScalarDecl} {y : J → d.Value}
      {limits : ScopedDraft (parameterTypes ks)}
      (b : ScalarBodyFor ks d vs y) (ready : b.Prepared limits.forReturn) :
      PreparedReturn fixedDecl ks vs d y b.term.expr
  | scalar {ds : List ScalarDecl} {J : Type v} {vs : J → ScalarDecl.Arguments ds}
      {d : ScalarDecl} {y : J → d.Value} {limits : ScopedDraft (ds.map ScalarDecl.type)}
      (b : ScalarDecl.Body ds d vs y) (ready : b.Prepared limits.forReturn) :
      PreparedReturn id ds vs d y b.term.expr

theorem PreparedReturn.cost {K : Type} {decl : K → ScalarDecl} {ks : List K}
    {vs : I → (j : Fin ks.length) → (decl (ks.get j)).Input}
    {d : ScalarDecl} {y : I → d.Value} {a} (h : PreparedReturn decl ks vs d y a) : a.scalarCost := by
  cases h with
  | integer b _ | scalar b _ => exact b.term.scalarCost

/-- Reindex the typed operands by their existing prototype. -/
def parameterTerms {K : Type} (decl : K → ScalarDecl) : (ks : List K) →
    ((i : Fin ks.length) → CExpr (ScopedDraft scope) (decl (ks.get i)).type) →
    (i : Fin (ks.map fun k => (decl k).type).length) →
    @CExpr (ScopedDraft scope) _ ((ks.map fun k => (decl k).type).get i)
      ((CVarScope.ofScalars decl ks).witnessAt i)
  | [], _, i => Fin.elim0 i
  | _ :: _, args, ⟨0,_⟩ => args 0
  | _ :: ks, args, ⟨j+1,h⟩ =>
    parameterTerms decl ks (fun i => args i.succ) ⟨j,Nat.lt_of_succ_lt_succ h⟩

/-- All source traversals see exactly the ordered arguments used by the
derivation. No conversion or operand is added during reindexing. -/
theorem parameterTerms_map {β : Type u} {K : Type} {decl : K → ScalarDecl} {ks : List K}
    (args : (i : Fin ks.length) → CExpr (ScopedDraft scope) (decl (ks.get i)).type)
    (f : {α : Type} → [IsCType α] → CExpr (ScopedDraft scope) α → β) :
    (List.ofFn fun i => @f ((ks.map fun k => (decl k).type).get i) ((CVarScope.ofScalars decl ks).witnessAt i)
        (parameterTerms decl ks args i)) = List.ofFn (fun i => f (args i)) := by
  induction ks with
  | nil => rfl
  | cons k ks ih =>
    simp only [List.length_cons,List.ofFn_succ]
    exact congrArg (List.cons (f (args 0))) (ih (fun i => args i.succ))

end Native.IntegerCall

open Native.IntegerCall

/-- Read the integer result of the original construction at its declared kind. -/
def CFunc.Body.intAt {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    (b : CFunc.Body [] term) {k : IntKind} (kind : b.decl = .integer (.fixed k))
    (i : b.inputs) : Int := cast (congrArg ScalarDecl.Value kind) (b.value i)

open Clight.FloatModel

set_option genSizeOf false in
/-- Source evidence for a return over global function slots. Each constructor
determines the original CExpr and its mathematical value on the input family.
No data slot or parameter is silently assumed to be initialized. -/
inductive CExpr.ComputesScalar : {globals : List Type} → (ctx : ScopedDraft globals) → {I : Type v} →
    (d : ScalarDecl) → (I → d.Value) → CExpr (ScopedDraft globals) d.type →
      Type (max 2 (v+1)) where
  | scalar {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {d : ScalarDecl} {x : I → d.Value}
      (a : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) d x) :
      ComputesScalar ctx d x a.term.expr
  | call {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{v} [] term}
      {n dt dm} {cost : SourceCosts} (path : body.Chain n dt dm (@cost))
      {k : IntKind} (kind : body.decl = .integer (.fixed k)) (input : I → body.inputs)
      (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type))
        false (IntegerDecl.fixed k).type))
      (accounted : ctx.coversCall globals
        ⟨ref.toNat,CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (IntegerDecl.fixed k).type,dt,dm⟩ cost) :
      ComputesScalar ctx (.integer (.fixed k)) (fun i => body.intAt kind (input i)) (.invoke ref (fun i => Fin.elim0 i) dt dm)
  | stored {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {slots : List Type} {inner : ScopedDraft slots} {J : Type v} {d : ScalarDecl} {y : J → d.Value}
      {term : CExpr (ScopedDraft slots) d.type}
      (callee : ComputesScalar inner d y term) (resources : ResourceProof (inner.forActivation 0) term)
      (input : I → J)
      (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type))
        false d.type)) :
      ComputesScalar ctx d (fun i => y (input i))
        (.invoke ref (fun i => Fin.elim0 i) (CFunc.returnWork term) (exprMemFn term))
  /-- Evaluate each converted argument in the caller. The input supplied to
  the stored scalar proof must agree with every value in the prototype. -/
  | apply {globals : List Type} {ctx : ScopedDraft globals} {I J : Type v}
      {K : Type} {decl : K → ScalarDecl} {ks : List K} {r : ScalarDecl}
      {xs : I → (j : Fin ks.length) → (decl (ks.get j)).Value}
      {a : (j : Fin ks.length) → CExpr (ScopedDraft globals) (decl (ks.get j)).type}
      {vs : J → (j : Fin ks.length) → (decl (ks.get j)).Input} {y : J → r.Value}
      {body : CExpr (ScopedDraft (ks.map fun k => (decl k).type)) r.type}
      (args : (j : Fin ks.length) → ComputesScalar ctx (decl (ks.get j))
        (fun i => xs i j) (a j))
      (callee : PreparedReturn decl ks vs r y body)
      (input : I → J) (actual : ∀ i, vs (input i) = fun j => (decl (ks.get j)).asInput (xs i j))
      (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.ofScalars decl ks) false r.type)) :
      ComputesScalar ctx r (fun i => y (input i))
        (.invoke ref (parameterTerms decl ks a) (CFunc.returnWork body) (CFunc.returnCells body))
  /-- Only a defined truncation can become an integer operand. The
  obligation is over the selected input domain, including branch guards. -/
  | fromFloat {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {fmt} {x : I → FloatObservation} {a} (dst : IntKind)
      (arg : ComputesScalar ctx (.floating fmt) x a) {z : I → Int}
      (defined : ∀ i, FloatModel.floatToInt fmt dst (x i) = some (z i)) :
      ComputesScalar ctx (.integer (.fixed dst)) z (.cast a (.floatToInteger fmt dst.size dst.signed))
  | toFloat {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {k : IntegerDecl} {x : I → Int} {a} (dst : BinaryFloatFormat)
      (arg : ComputesScalar ctx (.integer k) x a) :
      ComputesScalar ctx (.floating dst) (fun i => integerObservation dst (x i))
        (.cast a (FloatTerm.castWitness k dst))
  | floatCast {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {fmt} {x : I → FloatObservation} {a} (dst : BinaryFloatFormat)
      (arg : ComputesScalar ctx (.floating fmt) x a) :
      ComputesScalar ctx (.floating dst) (fun i => FloatModel.changeFormat fmt dst (x i))
        (.cast a (.floatFormat fmt dst))
  | floatNeg {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {fmt} {x : I → FloatObservation} {a} (arg : ComputesScalar ctx (.floating fmt) x a) :
      ComputesScalar ctx (.floating fmt) (fun i => FloatModel.negFloat fmt (x i))
        (.unop (In := CFloatType fmt.size) (Out := CFloatType fmt.size) CNegOp.neg a)
  | floatNot {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {fmt} {x : I → FloatObservation} {a} (arg : ComputesScalar ctx (.floating fmt) x a) :
      ComputesScalar ctx (.integer (.fixed .s32)) (fun i => FloatModel.notFloat fmt (x i))
        (.unop (In := CFloatType fmt.size) (Out := CIntType .I32 true) CNotOp.not a)
  /-- Use the existing scalar operation at the common precision. The
  operands determine both the term and the value at each input. -/
  | floatBinary {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {fmt d} {x y : I → FloatObservation} {a b} (op : BinaryFloat fmt d)
      (left : ComputesScalar ctx (.floating fmt) x a) (right : ComputesScalar ctx (.floating fmt) y b) :
      ComputesScalar ctx d (fun i => op.value (x i) (y i)) (op.source a b)
  | convert {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {k} {x : I → Int} {a} (dst : IntKind) (arg : ComputesScalar ctx (.integer (.fixed k)) x a) :
      ComputesScalar ctx (.integer (.fixed dst)) (fun i => convertInt dst (x i)) (.cast a (.integer dst.size dst.signed))
  | unary {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {k} {x z : I → Int} {a} (op : UnaryIntOp) (wide : promoteInt k = k)
      (arg : ComputesScalar ctx (.integer (.fixed k)) x a) (defined : ∀ i, unaryAt op k (x i) = some (z i)) :
      ComputesScalar ctx (.integer (.fixed (unaryResultKind op k))) z (IntegerTerm.unaryExpr op k wide a)
  | binary {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}
      {k j d} {x y z : I → Int} {a b} (op : BinaryInteger k j d)
      (left : ComputesScalar ctx (.integer (.fixed k)) x a) (right : ComputesScalar ctx (.integer (.fixed j)) y b)
      (defined : ∀ i, op.Apply (x i) (y i) (z i)) :
      ComputesScalar ctx (.integer (.fixed d)) z (op.source a b)
  | tern {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {j k}
      {x : I → Int} {y : {i // x i ≠ 0} → Int} {z : {i // x i = 0} → Int} {g a b}
      (guard : ComputesScalar ctx (.integer (.fixed j)) x g) (yes : ComputesScalar ctx (.integer (.fixed k)) y a) (no : ComputesScalar ctx (.integer (.fixed k)) z b)
      (wide : promoteInt k = k) :
      ComputesScalar ctx (.integer (.fixed k)) (fun i => if h : x i = 0 then z ⟨i,h⟩ else y ⟨i,h⟩) (.tern g a b)
  | land {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {k}
      {x : I → Int} {y : {i // x i ≠ 0} → Int} {a b}
      (left : ComputesScalar ctx (.integer (.fixed k)) x a) (right : ComputesScalar ctx (.integer (.fixed k)) y b) :
      ComputesScalar ctx (.integer (.fixed .s32)) (fun i => show Int from if h : x i = 0 then 0 else if y ⟨i,h⟩ ≠ 0 then 1 else 0)
        (.binop (In := CIntType k.size k.signed) (Out := CInt32Type) CLandOp.land a b)
  | lor {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {k}
      {x : I → Int} {y : {i // x i = 0} → Int} {a b}
      (left : ComputesScalar ctx (.integer (.fixed k)) x a) (right : ComputesScalar ctx (.integer (.fixed k)) y b) :
      ComputesScalar ctx (.integer (.fixed .s32)) (fun i => show Int from if h : x i = 0 then (if y ⟨i,h⟩ ≠ 0 then 1 else 0) else 1)
        (.binop (In := CIntType k.size k.signed) (Out := CInt32Type) CLorOp.lor a b)

/-- Fixed-width integer computations remain the operands of the integer
operators and supply the converted arguments of an integer prototype. -/
abbrev CExpr.ComputesInt {globals : List Type} (ctx : ScopedDraft globals) {I : Type v}
    (k : IntKind) (x : I → Int) (e : CExpr (ScopedDraft globals) (IntegerDecl.fixed k).type) :=
  CExpr.ComputesScalar ctx (.integer (.fixed k)) x e

namespace CExpr.ComputesScalar
section
variable {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {k : IntKind}
    {x : I → Int} {e : CExpr (ScopedDraft globals) (IntegerDecl.fixed k).type}

/-- The original integer interface uses the general checked scalar leaf. -/
abbrev pure (a : CheckedInteger (ScopedDraft globals) (fun _ : I => fun _ => none) (.fixed k) x) :
    ComputesInt ctx k x a.term.expr :=
  scalar a.scalar

/-- Reuse the checked bit-pattern literal at its exact format. -/
def literal {fmt : BinaryFloatFormat} (v : FloatLiteral fmt) :
    ComputesScalar ctx (.floating fmt) (fun _ : I => .bitPattern v.bits.toNat)
      (v.expr (ScopedDraft globals)) :=
  scalar v.checked.scalar

/-- Apply the usual arithmetic conversions in the arms, so only the
selected conversion executes. The result has the promoted common kind. -/
def select {l r} {y : {i // x i ≠ 0} → Int} {z : {i // x i = 0} → Int} {a b}
    (guard : ComputesInt ctx k x e) (yes : ComputesInt ctx l y a) (no : ComputesInt ctx r z b) :=
  tern guard (convert (commonInt l r) yes) (convert (commonInt l r) no) (common_promoted l r)
end

variable {globals : List Type} {ctx : ScopedDraft globals} {I : Type v}

section
variable {src dst : BinaryFloatFormat} {x y : I → FloatObservation} {a b}

/-- Convert both operands in the source, as in CheckedScalarExpr.
Each conversion then contributes to all selected resource models. -/
def combineFloat {d : ScalarDecl} (op : BinaryFloat (commonFloatFormat src dst) d)
    (l : ComputesScalar ctx (.floating src) x a) (r : ComputesScalar ctx (.floating dst) y b) :=
  floatBinary op (l.floatCast (commonFloatFormat src dst)) (r.floatCast (commonFloatFormat src dst))

def floatArithmetic (op : RingOp) (l : ComputesScalar ctx (.floating src) x a)
    (r : ComputesScalar ctx (.floating dst) y b) :=
  combineFloat (.ring op) l r

def floatDivide (l : ComputesScalar ctx (.floating src) x a) (r : ComputesScalar ctx (.floating dst) y b) :=
  combineFloat .divide l r

def floatCompare (op : CmpOp) (l : ComputesScalar ctx (.floating src) x a)
    (r : ComputesScalar ctx (.floating dst) y b) :=
  combineFloat (.compare op) l r

end

/-- A fresh model can price even a repeated use of the same callee.
The agreement with the original expression under registry pricing is
proved in Program. -/
def charges {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {x : I → d.Value} {e} (proof : ComputesScalar ctx d x e) : SourceCosts := fun prices =>
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ a => a.term.expr.operationCharges none prices
  | @ComputesScalar.call _ _ _ _ _ _ _ _ _ _ cost _ _kind _ _ _ _ => CResource.seqCombine (cost prices) prices.dispatch
  | @ComputesScalar.stored _ _ _ _ _ _ _d _ _ callee _ _ _ =>
    CResource.seqCombine (SourceCosts.activation callee.charges 0 prices) prices.dispatch
  | @ComputesScalar.apply _ _ _ _ _ decl ks _kind _ _ _ _ body args _ _ _ _ =>
    (List.ofFn fun i => (args i).charges prices).foldr CResource.seqCombine
      (CResource.seqCombine
        (SourceCosts.activation (body.operationCharges none) (ks.map fun k => (decl k).type).length prices)
        prices.dispatch)
  | @ComputesScalar.toFloat _ _ _ k _ a dst arg =>
    CResource.seqCombine (arg.charges prices) (localCharge prices (.cast a (FloatTerm.castWitness k dst)))
  | @ComputesScalar.fromFloat _ _ _ fmt _ a dst arg _ _ =>
    CResource.seqCombine (arg.charges prices) (localCharge prices (.cast a (.floatToInteger fmt dst.size dst.signed)))
  | @ComputesScalar.floatCast _ _ _ fmt _ a dst arg =>
    CResource.seqCombine (arg.charges prices) (localCharge prices (.cast a (.floatFormat fmt dst)))
  | @ComputesScalar.floatNeg _ _ _ fmt _ a arg =>
    CResource.seqCombine (arg.charges prices) (localCharge prices
      (.unop (In := CFloatType fmt.size) (Out := CFloatType fmt.size) CNegOp.neg a))
  | @ComputesScalar.floatNot _ _ _ fmt _ a arg =>
    CResource.seqCombine (arg.charges prices) (localCharge prices
      (.unop (In := CFloatType fmt.size) (Out := CIntType .I32 true) CNotOp.not a))
  | @ComputesScalar.convert _ _ _ _ _ a dst arg =>
    CResource.seqCombine (arg.charges prices) (localCharge prices (.cast a (.integer dst.size dst.signed)))
  | @ComputesScalar.unary _ _ _ _kind _ _ a op wide arg _ =>
    CResource.seqCombine (arg.charges prices) (localCharge prices (IntegerTerm.unaryExpr op _ wide a))
  | @ComputesScalar.binary _ _ _ _ _ _kind _ _ _ a b op l r _
  | @ComputesScalar.floatBinary _ _ _ _ _kind _ _ a b op l r =>
    CResource.seqCombine (CResource.seqCombine (l.charges prices) (r.charges prices)) (localCharge prices (op.source a b))
  | @ComputesScalar.tern _ _ _ _ _k _ _ _ _ _ _ guard yes no _ =>
    CResource.seqCombine (guard.charges prices) (CResource.branchCombine (yes.charges prices) (no.charges prices))
  | @ComputesScalar.land _ _ _ k _ _ a b l r =>
    CResource.seqCombine (CResource.seqCombine (l.charges prices) (r.charges prices))
      (localCharge prices (.binop (In := CIntType k.size k.signed) (Out := CInt32Type) CLandOp.land a b))
  | @ComputesScalar.lor _ _ _ k _ _ a b l r =>
    CResource.seqCombine (CResource.seqCombine (l.charges prices) (r.charges prices))
      (localCharge prices (.binop (In := CIntType k.size k.signed) (Out := CInt32Type) CLorOp.lor a b))

/-- Conjunction over a known prototype reduces to one obligation per
position, including repeated references. -/
def allArgs {n : Nat} (P : Fin n → Prop) : Prop := (List.ofFn P).foldr And True

theorem allArgs_iff {n : Nat} {P : Fin n → Prop} : allArgs P ↔ ∀ i, P i := by
  induction n with
  | zero => exact ⟨fun _ i => Fin.elim0 i,fun _ => True.intro⟩
  | succ n ih =>
    have eq : allArgs P = (P 0 ∧ allArgs (fun i : Fin n => P i.succ)) := by
      simp only [allArgs,List.ofFn_succ,List.foldr_cons]
    rw [eq,ih]
    exact ⟨fun h i => Fin.cases h.1 h.2 i,fun h => ⟨h 0,fun i => h i.succ⟩⟩

variable {d : ScalarDecl} {value : I → d.Value} {term : CExpr (ScopedDraft globals) d.type}

/-- Every reference to a computed return must cover its activation under the
caller’s resource models. Recurse in the callee's own context as well.
Direct calls carry this evidence in their constructor. -/
def Accounted (proof : ComputesScalar ctx d value term) : Prop := by
  induction proof with
  | scalar | call => exact True
  | @stored scope caller _ _ _ _ j _ term callee _ _ ref paid =>
    exact paid ∧ caller.coversCall scope
      ⟨ref.toNat,CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false j.type,
        CFunc.returnWork term,exprMemFn term⟩ (SourceCosts.activation callee.charges 0)
  | @apply scope caller _ _ _ decl ks r _ _ _ _ body _ _ _ _ ref paid =>
    exact allArgs paid ∧ caller.coversCall scope
      ⟨ref.toNat,CFunctionType (CVarScope.ofScalars decl ks) false r.type,
        CFunc.returnWork body,CFunc.returnCells body⟩
      (SourceCosts.activation (body.operationCharges none) (ks.map fun k => (decl k).type).length)
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih | unary _ _ _ _ ih => exact ih
  | binary _ _ _ _ l r | floatBinary _ _ _ l r | land _ _ l r | lor _ _ l r => exact l ∧ r
  | tern _ _ _ _ g t f => exact g ∧ t ∧ f

structure Prepared (proof : ComputesScalar ctx d value term) : Prop where
  domain : Nonempty I
  resources : ResourceProof (ctx.forActivation 0) term
  accounted : proof.Accounted

theorem prepare (proof : ComputesScalar ctx d value term) (domain : Nonempty I := by infer_instance)
    (resources : ResourceProof (ctx.forActivation 0) term := by exact sourceResources)
    (accounted : proof.Accounted := by exact sourceCosts) :
    proof.Prepared := ⟨domain,resources,accounted⟩

/-- Storing a pure scalar keeps its entire admission condition. The
surrounding scope contains globals, so the activation has no parameters. -/
theorem scalar_prepared_iff (ctx : ScopedDraft globals)
    (a : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) d value) :
    (scalar (ctx := ctx) a).Prepared ↔ a.Prepared (ctx.forActivation 0) :=
  ⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.domain,h.resources,True.intro⟩⟩

end CExpr.ComputesScalar

open Native.Heap

namespace LocalBinding.Body
variable {gs ts : List Type} {α β : Type} [IsCType α] [IsCType β]
    (b : Body gs ts α β)

def calls := exprCalls b.first ++
  b.more.fold (fun e _ => exprCalls e) List.append (exprCalls b.second)
def nested := exprNested b.first ++
  b.more.fold (fun e _ => exprNested e) List.append (exprNested b.second)

end LocalBinding.Body

namespace LocalBinding.Pointer

theorem Request.inventory {b : Pointer} {s} (r : Request b s) :
    exprCalls r.call = [b.site] ∧ exprNested r.call = [] := by
  have none : (List.ofFn fun i : Fin Traversal.search.formals.length =>
      @exprCalls (ScopedDraft s) _ (Traversal.search.formals.get i)
        (Traversal.search.params.witnessAt i) (r.args i)).flatten = [] := by
    change exprCalls (CExpr.var r.buffer : CExpr (ScopedDraft s) Traversal.ConstVoidPtr) ++
      (exprCalls r.key.expr ++ (exprCalls r.count.expr ++ [])) = []
    rw [r.key.no_calls,r.count.no_calls]
    rfl
  simp only [call,exprCalls,exprNested,none,slot,List.map_nil]
  exact ⟨rfl,trivial⟩

theorem Update.inventory {b : Pointer} {s} (u : Update b s) (p : Ref s) :
    exprCalls (u.call p) = [b.writerSite u.provider.toNat] ∧ exprNested (u.call p) = [] := by
  have none : (List.ofFn fun i : Fin (WriteThrough.slots LibcBuffer.byte).length =>
      @exprCalls (ScopedDraft s) _ ((WriteThrough.slots LibcBuffer.byte).get i)
        ((WriteThrough.params LibcBuffer.byte).witnessAt i)
        (WriteThrough.operands (d := LibcBuffer.byte) (.cast (.var p) .fromVoid) u.term.expr i)).flatten = [] := by
    change [] ++ (exprCalls u.term.expr ++ []) = []
    rw [u.term.no_calls]; rfl
  simp only [call,exprCalls,exprNested,none,List.map_nil]
  exact ⟨rfl,trivial⟩

def Uses (b : Pointer) (site : CallSite) :=
  site = b.site ∨ site.slot ≠ b.ref.toNat ∧ site.slot < b.globals.length ∧ site = b.writerSite site.slot

theorem Continues.inventory {b : Pointer} {s t} {a z : Ref s}
    {p : Locals s t} {e : CExpr (ScopedDraft t) CInt32Type}
    (h : Continues b a z p e) :
    (∀ site ∈ p.fold (fun e _ => exprCalls e) List.append (exprCalls e), b.Uses site) ∧
    p.fold (fun e _ => exprNested e) List.append (exprNested e) = [] := by
  induction h with
  | observe first latest hit =>
    cases b with | mk _ _ _ _ use _ => cases use <;> cases hit <;> exact ⟨(fun _ h => nomatch h),rfl⟩
  | save r next ih =>
    simp only [Locals.fold,r.inventory.1,r.inventory.2]
    refine ⟨?_,ih.2⟩
    intro site member
    exact (List.mem_cons.mp member).elim (fun h => .inl h) (ih.1 site)
  | store u next ih =>
    simp only [Locals.fold,u.inventory]
    refine ⟨?_,ih.2⟩
    intro site member
    rcases List.mem_cons.mp member with rfl | tail
    · exact .inr ⟨u.distinct,u.declared,rfl⟩
    · exact ih.1 site tail

theorem Block.inventory {b : Pointer} (c : Block b) :
    (∀ site ∈ c.body.calls, b.Uses site) ∧ c.body.nested = [] := by
  refine ⟨?_,c.checked.inventory.2⟩
  intro site member
  rcases List.mem_cons.mp member with rfl | tail
  · exact .inl rfl
  · exact c.checked.inventory.1 _ tail

end LocalBinding.Pointer

/-- A parameterized caller forwards its own formal arguments to a typed
global. The continuation is a checked expression in the extended scope.
It has access to the actual result of the prepared provider. -/
structure CFunc.BoundCall where
  ds : List ScalarDecl
  I : Type v
  inputs : I → ScalarDecl.Arguments ds
  k : IntKind
  result : I → Int
  range : ∀ i, InRange k (result i)
  limits : ScopedDraft (ds.map ScalarDecl.type)
  provider : ScalarDecl.Body ds (.integer (.fixed k)) inputs result
  ready : provider.Prepared limits.forReturn
  globals : List Type
  ref : CVarRef (ScopedDraft globals)
    (CFunctionType (ScalarDecl.parameters ds) false (IntegerDecl.fixed k).type)
  value : I → Int
  continuation : CheckedInteger
    (ScopedDraft ((globals ++ ds.map ScalarDecl.type) ++ [(IntegerDecl.fixed k).type]))
    (fun i j => if j = (globals ++ ds.map ScalarDecl.type).length then some (k,result i) else none)
    (.fixed .s32) value
  spec : Contracts.Contract (ScalarDecl.Arguments ds) Int Unit Empty Unit

namespace CFunc.BoundCall
variable (b : BoundCall.{v})

abbrev formals := b.ds.map ScalarDecl.type
abbrev scope := b.globals ++ b.formals
abbrev params := ScalarDecl.parameters b.ds
abbrev savedType := (IntegerDecl.fixed b.k).type

def site : CallSite :=
  ⟨b.ref.toNat,CFunctionType b.params false b.savedType,
    returnWork b.provider.term.expr,returnCells b.provider.term.expr⟩

def invoke : CExpr (ScopedDraft b.scope) b.savedType :=
  .invoke (LocalBinding.global b.ref b.formals) (LocalBinding.argument b.globals b.params)
    b.site.declaredTime b.site.declaredMem

def body : LocalBinding.Body b.globals b.formals b.savedType CInt32Type :=
  ⟨b.params,b.invoke,.done,b.continuation.term.expr⟩

theorem inventory : b.body.calls = [b.site] := by
  change exprCalls b.invoke ++ exprCalls b.continuation.term.expr = _
  rw [b.continuation.term.no_calls,List.append_nil]
  simp [invoke,exprCalls,LocalBinding.argument,LocalBinding.global,site]

def runs : Contracts.Behavior (ScalarDecl.Arguments b.ds) Int Unit Unit :=
  fun r => ∃ i, r = ⟨b.inputs i,(),b.value i,(),()⟩

def activation : SourceCosts :=
  SourceCosts.activation (b.provider.term.expr.operationCharges none) b.formals.length

/-- Check both expressions, the enclosing frame, callee coverage and
every semantic clause on the same domain of forwarded tuples. -/
structure Prepared (b : BoundCall.{v}) (ctx : ScopedDraft b.scope) : Prop where
  paid : b.body.Paid ctx
  covered : ctx.coversCall b.scope b.site b.activation
  correct : Contracts.Holds b.spec (fun _ _ => False) b.runs b.body.work b.body.cells

theorem Prepared.source {b : BoundCall.{v}} {ctx} (h : b.Prepared ctx) :
    CContext.Satisfies ctx b.spec (fun _ _ => False) b.runs b.body.work b.body.cells b.body.charges :=
  ⟨h.correct,(b.body.accepted h.paid).1,(b.body.accepted h.paid).2⟩

end CFunc.BoundCall

/-- The checked derivation is indexed by the very expressions retained
by the function. Scope, result type, charges, and inventory come from that
body in either interpretation. -/
inductive CFunc.Binding : {gs ts : List Type} → {α : Type} → [IsCType α] →
    LocalBinding.Body gs ts α CInt32Type → Type (max 2 (v+1)) where
  | scalar (b : CFunc.BoundCall.{v}) {ctx} (ready : b.Prepared ctx) : Binding b.body
  | pointer (b : LocalBinding.Pointer) {ctx} (ready : b.Prepared ctx) : Binding b.body
  | continued {b : LocalBinding.Pointer} (c : b.Block) {ctx} (ready : c.Prepared ctx) : Binding c.body

namespace CFunc.Binding
variable {gs ts : List Type} {α : Type} [IsCType α] {body : LocalBinding.Body gs ts α CInt32Type}

def activation : Binding.{v} body → Nat → Nat → SourceCosts
  | .scalar b _ => fun _ _ => b.activation
  | .pointer .. => fun _ => Traversal.search.price
  | @Binding.continued b _ _ _ => b.price

end CFunc.Binding

/-- Cost analysis can refer to measured expressions and external contracts.
Only a definition with a prepared source body is executable. -/
inductive CFunc where
| withBinding {gs ts : List Type} {α : Type} [IsCType α]
    (body : LocalBinding.Body gs ts α CInt32Type) (proof : CFunc.Binding.{v} body) : CFunc
| withBody {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (prototype : CFunctionType params false α) {body : CExpr (ScopedDraft ts) α}
    (definition : CFunc.Body.{v} ts body) : CFunc
| withParameters {ds : List ScalarDecl} {I : Type v} {vs : I → ScalarDecl.Arguments ds}
    {d : ScalarDecl} {out : I → d.Value} {ctx : ScopedDraft (ds.map ScalarDecl.type)}
    (b : ScalarDecl.Body ds d vs out) (ready : b.Prepared ctx.forReturn) : CFunc
| withCall {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    (body : CFunc.Body.{v} [] term) {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}
    (path : body.Chain (n+1) dt dm (@cost)) : CFunc
| withComputed {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}
    (proof : CExpr.ComputesScalar ctx d x e) (ready : proof.Prepared) : CFunc
| withSteps {lit : CheckedStaticLiteral} {update observe}
    (body : Returning lit update observe) {need : SourceRequirement}
    (ready : Admitted body need) : CFunc
| withWriter {d : ScalarDecl} (r : WriteThrough.Rhs d)
| withTraversal (op : Traversal) {ctx : Nat → ScopedDraft op.scope}
    (ready : op.Ready ctx) : CFunc
| measured {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (prototype : CFunctionType params false α)
    (body : CExpr Γ α)
    (declaredTime declaredMem : Nat → Nat)
    (hle : (∀ n, exprTimeBound body n ≤ declaredTime n) ∧
           (∀ n, exprMemBound body n ≤ declaredMem n)) : CFunc
| leaf {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (prototype : CFunctionType params false α) (declaredTime declaredMem : Nat → Nat) : CFunc

/-- The original writer is the scalar argument with no transformation. -/
abbrev CFunc.writer (d : ScalarDecl) : CFunc.{v} := .withWriter (.argument (d := d))

/-- A measured contract cannot supply this witness. -/
inductive CFunc.Executable : CFunc.{v} → Prop where
  | binding {gs ts : List Type} {α : Type} [IsCType α]
      {body : LocalBinding.Body gs ts α CInt32Type} {proof : CFunc.Binding.{v} body} :
      Executable (.withBinding body proof)
  | defined {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
      {prototype : CFunctionType params false α} {body : CExpr (ScopedDraft ts) α}
      {definition : CFunc.Body.{v} ts body} : Executable (.withBody prototype definition)

  | parameters {ds : List ScalarDecl} {I : Type v} {vs : I → ScalarDecl.Arguments ds}
      {d : ScalarDecl} {out : I → d.Value} {ctx : ScopedDraft (ds.map ScalarDecl.type)}
      {b : ScalarDecl.Body ds d vs out} {ready : b.Prepared ctx.forReturn} :
      Executable (.withParameters b ready)
  | caller {α : Type} [IsCType α] {term : CExpr DraftCtx α}
      {body : CFunc.Body.{v} [] term} {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}
      {path : body.Chain (n+1) dt dm cost} : Executable (.withCall body path)
  | computed {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}
    {proof : CExpr.ComputesScalar ctx d x e} {ready} : Executable (.withComputed proof ready)
  | steps {lit : CheckedStaticLiteral} {update observe} {body : Returning lit update observe}
      {need : SourceRequirement} {ready : Admitted body need} :
      Executable (.withSteps body ready)

  | writer {d} {r : WriteThrough.Rhs d} : Executable (.withWriter r)
  | traversal {op : Traversal} {ctx : Nat → ScopedDraft op.scope} {ready : op.Ready ctx} :
      Executable (.withTraversal op ready)

def CFunc.parameters : CFunc → List Type
  | @CFunc.withBinding _ ts _ _ _ _ => ts
  | @CFunc.withWriter d _ => WriteThrough.slots d
  | .withTraversal op _ => op.formals
  | @CFunc.withBody _ _ ts _ _ _ _ => ts
  | @CFunc.withParameters ds _ _ _ _ _ _ _ => ds.map ScalarDecl.type
  | @CFunc.withCall _ _ _ _ _ _ _ _ _ | @CFunc.withComputed _ _ _ _ _ _ _ _ | .withSteps _ _ => []
  | @CFunc.measured _ _ _ _ ts _ _ _ _ _ _ => ts
  | @CFunc.leaf _ _ ts _ _ _ _ => ts

/-- The existing declaration supplies the exact type for lookup at a call site. -/
def CFunc.signature : CFunc → Type
| @CFunc.withBinding _ _ _ _ b _ => CFunctionType b.params false CInt32Type
| @CFunc.withWriter d _ => CFunctionType (WriteThrough.params d) false d.type
| .withTraversal op _ => op.signature
| @CFunc.withBody α _ _ params _ _ _ => CFunctionType params false α
| @CFunc.withParameters ds _ _ d _ _ _ _ => CFunctionType (ScalarDecl.parameters ds) false d.type
| @CFunc.withCall α _ _ _ _ _ _ _ _ => CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false α
| @CFunc.withComputed _ _ _ k _ _ _ _ =>
    CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false k.type
| .withSteps _ _ => Copy.Signature
| @CFunc.measured _ _ α _ _ params _ _ _ _ _ => CFunctionType params false α
| @CFunc.leaf α _ _ params _ _ _ => CFunctionType params false α

def CFunc.declaredTime : CFunc → Nat → Nat
| @CFunc.withBinding _ _ _ _ b _ => b.work.val
| .withWriter r => r.time
| .withTraversal op _ => op.work.val
| @CFunc.withBody _ _ _ _ _ body _ => returnWork body
| .withParameters b _ => returnWork b.term.expr
| @CFunc.withCall _ _ _ _ _ dt _ _ _ => dt
| @CFunc.withComputed _ _ _ _ _ e _ _ => returnWork e
| .withSteps body _ => (body.time Write.assignment Observe.expression).val
| @CFunc.measured _ _ _ _ _ _ _ _ dt _ _ => dt
| @CFunc.leaf _ _ _ _ _ dt _ => dt

def CFunc.declaredMem : CFunc → Nat → Nat
| @CFunc.withBinding _ _ _ _ b _ => b.cells.val
| .withWriter r => r.cells
| .withTraversal op _ => op.cells.val
| @CFunc.withBody _ _ _ _ _ body _ => returnCells body
| .withParameters b _ => returnCells b.term.expr
| @CFunc.withCall _ _ _ _ _ _ dm _ _ => dm
| @CFunc.withComputed _ _ _ _ _ e _ _ => exprMemFn e
| .withSteps body _ => (body.cells Write.assignment Observe.expression).val
| @CFunc.measured _ _ _ _ _ _ _ _ _ dm _ => dm
| @CFunc.leaf _ _ _ _ _ _ dm => dm

/-- Price the body in the caller's model. Parameter bindings stay live
through the return. The parameterless sequence writes one declared table.
A leaf has no body from which to derive prices and remains an assumption. -/
def CFunc.sourceCharges : CFunc → Option (Nat → SourceCosts)
  | @CFunc.withBinding _ _ _ _ body proof => some (body.usingProviders proof.activation)
  | .withWriter r => some (fun _ => r.charges)
  | .withTraversal op _ => some op.price
  | @CFunc.withBody _ _ ts _ _ body _ =>
    some (fun _ => (SourceCosts.activation (body.operationCharges none) ts.length))
  | @CFunc.withParameters ds _ _ _ _ _ b _ =>
    some (fun _ => (SourceCosts.activation (b.term.expr.operationCharges none) (ds.map ScalarDecl.type).length))
  | @CFunc.withCall _ _ _ _ _ _ _ cost _ => some (fun _ => cost)
  | @CFunc.withComputed _ _ _ _ _ _ proof _ =>
    some (fun _ => (SourceCosts.activation proof.charges 0))
  | @CFunc.withSteps lit _ _ body _ _ =>
    some (fun _ => (fun prices => body.cost Write.assignment Observe.expression (CExpr.localCharge prices)
      (prices.store lit.source.element.type) (prices.returning 0)))
  | @CFunc.measured _ _ _ _ ts _ _ body _ _ _ =>
    some (fun _ => (SourceCosts.activation (fun prices => body.resource (CExpr.localCharge prices)) ts.length))
  | @CFunc.leaf _ _ _ _ _ _ _ => none

namespace CFunc.Binding
variable {gs ts : List Type} {α : Type} [IsCType α] {body : LocalBinding.Body gs ts α CInt32Type}

/-- The selected definition is checked at every actual site, including
all occurrences in a suffix. No lookup is requested for unused slots. -/
def provider : Binding.{v} body → Nat → CFunc.{v}
  | .scalar b _ => fun _ => .withParameters b.provider b.ready
  | .pointer b _ => fun _ => .withTraversal .search b.ready
  | @Binding.continued b _ _ _ => fun slot =>
    if slot = b.ref.toNat then .withTraversal .search b.ready else .withWriter (b.writers slot).body

theorem price (proof : Binding.{v} body) (slot : Nat) :
    (proof.provider slot).sourceCharges = some (proof.activation slot) := by
  cases proof with
  | scalar | pointer => rfl
  | @continued b c _ _ =>
    simp only [provider,activation,LocalBinding.Pointer.price]
    split <;> rfl

theorem inventory (proof : Binding.{v} body) (s : CallSite) (used : s ∈ body.calls) :
    let f := proof.provider s.slot
    s = ⟨s.slot,f.signature,f.declaredTime,f.declaredMem⟩ := by
  cases proof with
  | scalar b _ => rw [b.inventory,List.mem_singleton] at used; subst s; rfl
  | pointer b _ =>
    cases b with | mk _ _ _ _ use _ => cases use <;> cases List.mem_singleton.mp used <;> rfl
  | @continued b c _ _ =>
    rcases c.inventory.1 s used with rfl | ⟨ne,_,eq⟩
    · simp only [provider,LocalBinding.Pointer.site,ite_true]; rfl
    · simp only [provider,ite_eq_right ne]; exact eq

def Links (lookup : Nat → Option CFunc.{v}) (proof : Binding.{v} body) : Prop :=
  ∀ s ∈ body.calls, lookup s.slot = some (proof.provider s.slot)

theorem scalar_links (lookup : Nat → Option CFunc.{v}) (b : CFunc.BoundCall.{v}) {ctx}
    (ready : b.Prepared ctx) : Links lookup (.scalar b ready) ↔
      lookup b.ref.toNat = some (.withParameters b.provider b.ready) := by
  rw [Links,b.inventory,List.forall_mem_singleton]; rfl

theorem pointer_links (lookup : Nat → Option CFunc.{v}) (b : LocalBinding.Pointer) {ctx}
    (ready : b.Prepared ctx) : Links lookup (.pointer b ready) ↔
      lookup b.ref.toNat = some (.withTraversal .search b.ready) := by
  have single : b.body.calls = [b.site] := by cases b with | mk _ _ _ _ use _ => cases use <;> rfl
  rw [Links,single,List.forall_mem_singleton]; rfl

end CFunc.Binding

/-- For executable definitions the body is available. Price it directly
under the model for its own scope. An external leaf cannot supply this proof. -/
def CFunc.price {R : Type} [CResourceType R] [CResource R]
    (f : CFunc) (implemented : f.Executable) (size : Nat) (prices : SourceCharges R) : R :=
  let has : f.sourceCharges.isSome := by cases implemented <;> rfl
  (f.sourceCharges.get has) size prices

theorem CFunc.price_exact {R : Type} [CResourceType R] [CResource R]
    (f : CFunc) (implemented : f.Executable) (size : Nat) (prices : SourceCharges R)
    {body : Nat → SourceCosts} (eq : f.sourceCharges = some body) :
    f.price implemented size prices = body size prices := by
  have has : f.sourceCharges.isSome := by cases implemented <;> rfl
  exact congrArg (fun costs : Nat → SourceCosts => costs size prices)
    (Option.some.inj ((Option.some_get has).trans eq))

/-- An internal function cannot be priced below its derived body cost.
The signature and both declared costs are the ones carried by invoke. -/
def CFunc.AccountedAt {scope} (f : CFunc) (ctx : ScopedDraft scope) (slot size : Nat) : Prop :=
  match f.sourceCharges with
  | some body =>
    ctx.coversCall scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ (body size)
  | none => True

/-- A caller without an input-size witness needs coverage at every size. -/
def CFunc.Accounted {scope} (f : CFunc) (ctx : ScopedDraft scope) (slot : Nat) : Prop :=
  ∀ n, f.AccountedAt ctx slot n

theorem CFunc.accounted_iff {scope} (f : CFunc) (ctx : ScopedDraft scope) (slot : Nat)
    {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
    (law : SourceLaw R) (limit : R) {body : SourceCosts}
    (defined : f.sourceCharges = some (α := Nat → SourceCosts) (fun _ => body)) :
    f.Accounted (ctx.limiting prices law limit) slot ↔ f.Accounted ctx slot ∧
      law.covers (body prices)
        (prices.invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩) := by
  unfold Accounted AccountedAt
  rw [defined]
  simp only [forall_const]
  rfl

namespace CFunc.Body.Chain
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{v} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}

/-- Select the original expression at the head of this derivation.
The global scope can vary at each link. -/
def visit {A : Type u} (path : body.Chain (n+1) dt dm (@cost))
    (f : {scope : List Type} → CExpr (ScopedDraft scope) body.decl.type → A) : A := by
  cases path with
  | @push _ t m _ _ _ _ ref _ _ => exact f (body.callAt ref t m)

def definition (path : body.Chain n dt dm (@cost)) : CFunc.{v} := by
  cases n with
  | zero => exact .withBody (params := .nil) .mk body
  | succ _ => exact .withCall body path

theorem executable (path : body.Chain n dt dm (@cost)) : path.definition.Executable := by
  cases n
  · exact .defined
  · exact .caller

theorem contract (path : body.Chain n dt dm (@cost)) :
    path.definition.declaredTime = dt ∧ path.definition.declaredMem = dm ∧
    path.definition.sourceCharges = some (α := Nat → SourceCosts) (fun _ => cost) ∧
    path.definition.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false α := by
  cases path <;> exact ⟨rfl,rfl,rfl,rfl⟩

theorem signature (path : body.Chain n dt dm (@cost)) :
    path.definition.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type := by
  rw [path.contract.2.2.2]
  cases body with
  | @integer _ _ sz sg => cases sz <;> cases sg <;> rfl
  | floating | scalar => rfl

theorem price_step (path : body.Chain n dt dm (@cost)) {globals} (ctx : ScopedDraft globals)
    (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type))
    (resources accounted) {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R) :
    let next := path.push ctx ref resources accounted
    next.definition.price next.executable 0 prices =
      CResource.seqCombine (CResource.seqCombine (path.definition.price path.executable 0 prices)
        prices.dispatch) (prices.returning 0) := by
  rw [CFunc.price_exact _ path.executable 0 prices path.contract.2.2.1]
  rfl

theorem costs (path : body.Chain n dt dm (@cost)) (size : Nat) :
    path.definition.declaredTime size = exprTimeFn term size + 1 + 2 * n ∧
    path.definition.declaredMem size = exprMemFn term size := by
  suffices dt size = exprTimeFn term size + 1 + 2 * n ∧ dm size = exprMemFn term size by
    cases path <;> exact this
  induction path with
  | base => exact ⟨rfl,rfl⟩
  | @push depth t m _ _ _ _ _ _ _ ih =>
    change 0 + t size + 1 + 1 = _ ∧ m size = _
    omega

end CFunc.Body.Chain

def CFunc.bodyTime : CFunc → Nat → Nat
| @CFunc.withBinding _ _ _ _ b _ => b.blockWork.val
| .withWriter r => r.operations.time.val
| .withTraversal op _ => (BoundedScan.scanWork op.expr).val
| @CFunc.withBody _ _ _ _ _ body _ => exprTimeBound body
| .withParameters b _ => exprTimeBound b.term.expr
| @CFunc.withCall _ _ _ _ _ _ _ _ path => path.visit (fun call => exprTimeBound call)
| @CFunc.withComputed _ _ _ _ _ e _ _ => exprTimeBound e
| .withSteps body _ => (body.time Write.assignment Observe.expression).val
| @CFunc.measured _ _ _ _ _ _ _ body _ _ _ => exprTimeBound body
| @CFunc.leaf _ _ _ _ _ dt _ => dt

def CFunc.bodyMem : CFunc → Nat → Nat
| @CFunc.withBinding _ _ _ _ b _ => fun n => b.blockCells.val n + b.saved
| .withWriter r => r.operations.cells.val
| .withTraversal op _ => fun n => (BoundedScan.scanCells op.expr).val n + op.saved
| @CFunc.withBody _ _ _ _ _ body _ => exprMemBound body
| .withParameters b _ => exprMemBound b.term.expr
| @CFunc.withCall _ _ _ _ _ _ _ _ path => path.visit (fun call => exprMemBound call)
| @CFunc.withComputed _ _ _ _ _ e _ _ => exprMemBound e
| .withSteps body _ => (body.cells Write.assignment Observe.expression).val
| @CFunc.measured _ _ _ _ _ _ _ body _ _ _ => exprMemBound body
| @CFunc.leaf _ _ _ _ _ _ dm => dm

def CFunc.calls : CFunc → List CallSite
| @CFunc.withBinding _ _ _ _ b _ => b.calls
| .withWriter _ => []
| .withTraversal op _ => exprCalls op.expr
| @CFunc.withBody _ _ _ _ _ body _ => exprCalls body
| .withParameters b _ => exprCalls b.term.expr
| @CFunc.withCall _ _ _ _ _ _ _ _ path => path.visit (fun call => exprCalls call)
| @CFunc.withComputed _ _ _ _ _ e _ _ => exprCalls e
| .withSteps body _ => Native.Static.collect exprCalls body
| @CFunc.measured _ _ _ _ _ _ _ body _ _ _ => exprCalls body
| @CFunc.leaf _ _ _ _ _ _ _ => []

def CFunc.nested : CFunc → List Nat
| @CFunc.withBinding _ _ _ _ b _ => b.nested
| .withWriter _ => []
| .withTraversal op _ => exprNested op.expr
| @CFunc.withBody _ _ _ _ _ body _ => exprNested body
| .withParameters b _ => exprNested b.term.expr
| @CFunc.withCall _ _ _ _ _ _ _ _ path => path.visit (fun call => exprNested call)
| @CFunc.withComputed _ _ _ _ _ e _ _ => exprNested e
| .withSteps body _ => Native.Static.collect exprNested body
| @CFunc.measured _ _ _ _ _ _ _ body _ _ _ => exprNested body
| @CFunc.leaf _ _ _ _ _ _ _ => []

/-- The parameter scope is the entire expression context. When empty,
even an invocation inside an unreachable operand would need a slot. -/
def CFunc.ClosedExpression : CFunc → Prop
  | @CFunc.withBody _ _ ts _ _ _ _ => ts = []
  | _ => False

instance CFunc.closedDecidable (f : CFunc) : Decidable f.ClosedExpression := by
  cases f with
  | @withBody _ _ ts _ _ _ _ => cases ts <;> unfold CFunc.ClosedExpression <;> infer_instance
  | _ => exact isFalse (fun h => h)


theorem exprNested_empty {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (e : CExpr Γ α) (none : exprCalls e = []) : exprNested e = [] := by
  induction e <;> simp only [exprCalls,exprNested,List.append_eq_nil_iff] at none ⊢
  case invoke => contradiction
  case tern _ _ _ g y n => exact ⟨⟨g none.1.1,y none.1.2⟩,n none.2⟩
  case binop l r | shift l r | ptrAdd l r | indexAt l r => exact ⟨l none.1,r none.2⟩
  all_goals first | rfl | (rename_i ih; exact ih none)

theorem CFunc.ClosedExpression.facts {f : CFunc} (h : f.ClosedExpression) :
    f.Executable ∧ f.calls = [] ∧ f.nested = [] := by
  cases f with
  | @withBody _ _ ts _ _ e _ =>
    change ts = [] at h
    subst ts
    have none : exprCalls e = [] := by
      cases eq : exprCalls e with
      | nil => rfl
      | cons site _ =>
        have bad := exprCalls_declared e (site := site) (by rw [eq]; exact List.mem_cons_self)
        change ([] : List Type)[site.slot]? = some _ at bad
        simp at bad
    exact ⟨.defined,none,exprNested_empty e none⟩
  | withBinding | withParameters | withCall | withComputed | withSteps | withTraversal | withWriter | measured | leaf => exact False.elim h


theorem CFunc.bodyLeDeclared (f : CFunc) :
    (∀ n, f.bodyTime n ≤ f.declaredTime n) ∧
    (∀ n, f.bodyMem n ≤ f.declaredMem n) :=
  match f with
  | @CFunc.withBody _ _ _ _ _ _ _ | .withParameters _ _ => ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_add_right _ _⟩
  | @CFunc.withCall _ _ _ _ _ _ _ _ path => by
    cases path
    exact ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_refl _⟩
  | @CFunc.withComputed _ _ _ _ _ _ _ _ => ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_refl _⟩
  | .withSteps _ _ => ⟨fun _ => Nat.le_refl _,fun _ => Nat.le_refl _⟩
  | @CFunc.withBinding _ _ _ _ _ _ | .withTraversal _ _ | .withWriter _ => ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_add_right _ _⟩
  | @CFunc.measured _ _ _ _ _ _ _ _ _ _ hle => hle
  | @CFunc.leaf _ _ _ _ _ _ _ => ⟨fun _ => Nat.le_refl _, fun _ => Nat.le_refl _⟩

/-- The body supplies both its exact charges and its semantic evidence. -/
def mkFuncWithBody {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (prototype : CFunctionType params false α) {body : CExpr (ScopedDraft ts) α}
    (definition : CFunc.Body.{v} ts body) : CFunc.{v} :=
  .withBody prototype definition

/-- The registry can analyze an expression before a callee has an implementation.
There is no executable body in this case, even if the cost inequalities hold. -/
def measureFunc {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (prototype : CFunctionType params false α)
    (body : CExpr Γ α)
    (declaredTime declaredMem : Nat → Nat)
    (hle : (∀ n, exprTimeBound body n ≤ declaredTime n) ∧
           (∀ n, exprMemBound body n ≤ declaredMem n)) : CFunc :=
  .measured prototype body declaredTime declaredMem hle

/-- External bounds are explicit assumptions. -/
def mkLeafFunc {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (prototype : CFunctionType params false α) (dt dm : Nat → Nat) : CFunc :=
  .leaf prototype dt dm

def funcMatchesCall (f : CFunc) (signature : Type) (dt dm : Nat → Nat) : Prop :=
  f.signature = signature ∧ f.declaredTime = dt ∧ f.declaredMem = dm

theorem funcMatchesCall_refl (f : CFunc) :
    funcMatchesCall f f.signature f.declaredTime f.declaredMem := ⟨rfl,rfl,rfl⟩

/-- Use the caller's declaration at the exact function type.
The body supplies only the contract, never the identifier. -/
def CFunc.invoke {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (f : CFunc)
    (callee : CVarRef Γ (CFunctionType params false α)) (_agrees : f.signature = CFunctionType params false α)
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i)) : CExpr Γ α :=
  .invoke callee args f.declaredTime f.declaredMem

/-- The body and each converted argument are charged even when a
callee is nested in an ordinary operand. Leaf costs are assumptions. -/
theorem CFunc.invoke_bounds {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (f : CFunc)
    (callee : CVarRef Γ (CFunctionType params false α)) (agrees : f.signature = CFunctionType params false α)
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i)) (n : Nat) :
    let times := List.ofFn fun i => @exprTimeFn Γ _ (ts.get i) (params.witnessAt i) (args i) n
    let cells := List.ofFn fun i => @exprMemFn Γ _ (ts.get i) (params.witnessAt i) (args i) n
    times.sum + f.bodyTime n + 1 ≤ exprTimeBound (f.invoke callee agrees args) n ∧
    f.bodyMem n ≤ exprMemBound (f.invoke callee agrees args) n ∧
    ∀ x ∈ cells, x ≤ exprMemBound (f.invoke callee agrees args) n := by
  intro times cells
  change _ ≤ times.sum + f.declaredTime n + 1 ∧
    f.bodyMem n ≤ cells.foldr Nat.max (f.declaredMem n) ∧
    ∀ x ∈ cells, x ≤ cells.foldr Nat.max (f.declaredMem n)
  refine ⟨Nat.succ_le_succ (Nat.add_le_add_left (f.bodyLeDeclared.1 n) _),?_⟩
  clear_value cells
  induction cells with
  | nil => exact ⟨f.bodyLeDeclared.2 n,by simp⟩
  | cons x xs ih =>
    refine ⟨Nat.le_trans ih.1 (Nat.le_max_right _ _),fun y hy => ?_⟩
    rcases List.mem_cons.mp hy with rfl | h
    · exact Nat.le_max_left _ _
    · exact Nat.le_trans (ih.2 _ h) (Nat.le_max_right _ _)

end LeanC
