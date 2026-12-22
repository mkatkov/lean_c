import LeanC.Contract
import LeanC.Program

/-! Exact lookup and specialization of a pure scalar contract. A callee
can admit more tuples than the caller uses. Which extensions transfer? -/
namespace LeanC.Contracts.Scalar
open LeanC.Clight LeanC.CExpr.ComputesScalar

/-- Pure scalar bodies have no caller-visible state, writes or events. -/
abbrev Spec (ds : List ScalarDecl) (r : ScalarDecl) :=
  Contract (ScalarDecl.Arguments ds) r.Value Unit Empty Unit

variable {ds : List ScalarDecl} {r : ScalarDecl} {J I : Type}
  {vs : J → ScalarDecl.Arguments ds} {y : J → r.Value}
  {limits : ScopedDraft (ds.map ScalarDecl.type)}
  {b : ScalarDecl.Body ds r vs y} {ready : b.Prepared limits.forReturn}
  {p : CProgram.{0}} {slot : Nat} {c : Spec ds r}

def graph {A B K : Type} (input : K → A) (out : K → B) : Behavior A B Unit Unit :=
  fun e => ∃ i, e = ⟨input i,(),out i,(),()⟩

/-- The stored indices fix both observations and the source cost including
the return and one cell per formal. The caller pays for dispatch separately. -/
def Meets (c : Spec ds r) (b : ScalarDecl.Body ds r vs y) (ready : b.Prepared limits.forReturn) :=
  let f := CFunc.withParameters b ready
  Holds c (fun _ _ => False) (graph vs y) ⟨f.declaredTime⟩ ⟨f.declaredMem⟩

def Published (p : CProgram.{0}) (slot : Nat) (c : Spec ds r) : Prop :=
  ∃ (J : Type) (vs : J → ScalarDecl.Arguments ds) (y : J → r.Value)
    (budget : ScopedDraft (ds.map ScalarDecl.type)) (b : ScalarDecl.Body ds r vs y)
    (paid : b.Prepared budget.forReturn),
    programFindFunc p slot = some (.withParameters b paid) ∧ Meets c b paid

/-- Module composition can change the slot while keeping the definition.
The declaration's full publication, including all extensions, follows it. -/
theorem Published.transport {p' : CProgram.{0}} {slot' : Nat}
    (same : programFindFunc p slot = programFindFunc p' slot') :
    Published p slot c ↔ Published p' slot' c := by
  unfold Published
  rw [same]

theorem lookup_iff (found : programFindFunc p slot = some (.withParameters b ready)) :
    Published p slot c ↔ Meets c b ready := by
  constructor
  · rintro ⟨_,_,_,_,_,_,atSlot,h⟩
    cases programFindFunc_unique atSlot found
    exact h
  · exact fun h => ⟨_,_,_,_,_,_,found,h⟩

variable {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))

/-- The precondition is equivalent to the existing reindexing obligation,
even when a prepared body uses a non-injective parameterization. -/
theorem converted_iff (found : programFindFunc p slot = some (.withParameters b ready))
    (pub : Published p slot c) :
    (∃ pick : I → J, ∀ i, vs (pick i) = scalarOperands args i) ↔
      ∀ i, c.requires (scalarOperands args i) () := by
  have h := (lookup_iff found).mp pub
  constructor
  · rintro ⟨pick,actual⟩ i
    rw [← actual i]
    exact h.allowed _ ⟨pick i,rfl⟩
  · intro allowed
    have existsPick : ∀ i, ∃ j, vs j = scalarOperands args i := by
      intro i
      obtain ⟨_,⟨j,rfl⟩,same,_⟩ := h.covers _ _ (allowed i)
      exact ⟨j,same⟩
    exact Classical.axiomOfChoice existsPick

private theorem selected_run {tuple : I → ScalarDecl.Arguments ds} (pick : I → J)
    (actual : ∀ i, vs (pick i) = tuple i) :
    ∀ e, graph tuple (fun i => y (pick i)) e → graph vs y e := by
  rintro _ ⟨i,rfl⟩
  refine ⟨pick i,?_⟩
  rw [actual]

/-- Restrict the callee to the actual tuples without dropping clauses.
The old cost bounds still cover the callee. Reestablishing each extension
on the smaller behavior is necessary and sufficient. -/
theorem specialize_iff (found : programFindFunc p slot = some (.withParameters b ready))
    (pub : Published p slot c)
    (pick : I → J) (actual : ∀ i, vs (pick i) = scalarOperands args i) :
    let call := applyParametersAt (p := p) slot b ready args pick actual found
    let selected := graph (scalarOperands args) call.result
    let f := CFunc.withParameters b ready
    Holds {c with requires := fun xs _ => ∃ i, scalarOperands args i = xs}
      (fun _ _ => False) selected ⟨f.declaredTime⟩ ⟨f.declaredMem⟩ ↔
      ∀ q ∈ c.extensions, q selected := by
  intro call selected f
  have h := (lookup_iff found).mp pub
  have sub : ∀ e, selected e → graph vs y e := selected_run (y := y) pick actual
  refine ⟨fun g => g.extensions,fun clauses =>
    ⟨?_,?_,fun e he => h.ensures e (sub e he),fun e he => h.modifies e (sub e he),
      fun e he => h.history e (sub e he),h.bounds,clauses⟩⟩
  · rintro _ _ ⟨i,rfl⟩
    exact ⟨_,⟨i,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨i,rfl⟩
    exact ⟨i,rfl⟩

/-- Carry a contract to the callee observations selected by this call.
The complete caller still requires its own preparation, which covers
argument evaluation, conversion, the callee price and dispatch. -/
theorem invoke (found : programFindFunc p slot = some (.withParameters b ready))
    (pub : Published p slot c)
    (linked : ∀ j, (args j).2.2.Linked p)
    (pick : I → J) (actual : ∀ i, vs (pick i) = scalarOperands args i) :
    let call := applyParametersAt (p := p) slot b ready args pick actual found
    call.Linked p ∧ ∀ paid : call.Prepared,
      (∀ i, c.ensures (scalarOperands args i) () (call.result i) () ∧
        c.history ⟨scalarOperands args i,(),call.result i,(),()⟩ ∧
        let f := CFunc.withComputed call paid
        ∃ w m, ∀ n, call.pathCost i n = CExpr.Usage.exactCost w m ∧
          f.usage n (w+1) m ∧ w+1 ≤ f.declaredTime n ∧ m ≤ f.declaredMem n) ∧
      ∀ q ∈ c.extensions, Hereditary q → q (graph (scalarOperands args) call.result) := by
  intro call
  have h := (lookup_iff found).mp pub
  have sub : ∀ e, graph (scalarOperands args) call.result e → graph vs y e :=
    selected_run (y := y) pick actual
  refine ⟨⟨allArgs_iff.mpr linked,found⟩,fun paid => ⟨fun i => ?_,?_⟩⟩
  · have member := sub _ ⟨i,rfl⟩
    exact ⟨h.ensures _ member,h.history _ member,paid.activation i⟩
  · exact fun q hq down => down _ _ sub (h.extensions q hq)

/-- Two registered bodies may use different representations of their
input families. A functional postcondition fixes the return on equal
converted tuples. This includes two witnesses for the same slot. -/
theorem same_result {p' : CProgram.{0}} {slot' : Nat} {J' : Type}
    {vs' : J' → ScalarDecl.Arguments ds} {y' : J' → r.Value}
    {budget : ScopedDraft (ds.map ScalarDecl.type)}
    {other : ScalarDecl.Body ds r vs' y'} {paid : other.Prepared budget.forReturn}
    (found : programFindFunc p slot = some (.withParameters b ready))
    (next : programFindFunc p' slot' = some (.withParameters other paid))
    (first : Published p slot c) (second : Published p' slot' c)
    (unique : ∀ xs a b, c.ensures xs () a () → c.ensures xs () b () → a = b)
    (i : J) (j : J') (equal : vs i = vs' j) : y i = y' j := by
  have h := (lookup_iff found).mp first
  have k := (lookup_iff next).mp second
  apply unique (vs i)
  · exact h.ensures _ ⟨i,rfl⟩
  · rw [equal]
    exact k.ensures _ ⟨j,rfl⟩

end LeanC.Contracts.Scalar

namespace LeanC
open Clight Contracts Contracts.Scalar

variable {ds : List ScalarDecl} {r : ScalarDecl} {J : Type}
    {vs : J → ScalarDecl.Arguments ds} {y : J → r.Value}
    {ctx : ScopedDraft (ds.map ScalarDecl.type)}
    {b : ScalarDecl.Body ds r vs y} {c : Scalar.Spec ds r}

/-- A checked parameter expression fixes its syntax, typed inputs and result.
The graph must cover exactly the precondition, even for unused parameters. -/
structure CExpr.VerifiedScalar (ctx : ScopedDraft (ds.map ScalarDecl.type))
    (c : Scalar.Spec ds r) (b : ScalarDecl.Body ds r vs y) : Prop where
  domain : Nonempty J
  checked : CContext.Satisfies ctx c (fun _ _ => False) (graph vs y)
    (exprTimeCost b.term.expr) (exprMemCost b.term.expr) (b.term.expr.operationCharges none)

theorem CExpr.VerifiedScalar.prepared (h : VerifiedScalar ctx c b) : b.Prepared ctx :=
  ⟨.ofAdmission ((ctx.admits_iff _).mpr ⟨h.checked.accepted,h.checked.additional⟩),h.domain⟩

/-- The return keeps the expression proof. The caller must also meet the
context and the two contract bounds for the complete activation. -/
structure CFunc.VerifiedParameters (ctx : ScopedDraft (ds.map ScalarDecl.type))
    (c : Scalar.Spec ds r) (b : ScalarDecl.Body ds r vs y) : Prop where
  expression : CExpr.VerifiedScalar ctx c b
  accepted : ctx.requiresCost ⟨returnWork b.term.expr⟩ ⟨returnCells b.term.expr⟩
  additional : ctx.requiresResources
    (SourceCosts.activation (b.term.expr.operationCharges none) (ds.map ScalarDecl.type).length)
  bounds : ∀ n, returnWork b.term.expr n ≤ c.time n ∧ returnCells b.term.expr n ≤ c.memory n

namespace CFunc.VerifiedParameters

theorem prepared (h : VerifiedParameters ctx c b) : b.Prepared ctx.forReturn :=
  ⟨(CExpr.ResourceProof.return_iff _ _).mpr
    ⟨h.expression.prepared.resources,h.accepted,h.additional⟩,h.expression.domain⟩

def definition (h : VerifiedParameters ctx c b) : CFunc.{0} := .withParameters b h.prepared

theorem executable (h : VerifiedParameters ctx c b) : h.definition.Executable := .parameters

theorem checked (h : VerifiedParameters ctx c b) :
    CContext.Satisfies ctx c (fun _ _ => False) (graph vs y)
      ⟨h.definition.declaredTime⟩ ⟨h.definition.declaredMem⟩
      (h.definition.sourceCharges.get rfl 0) :=
  ⟨{h.expression.checked.toHolds with bounds := h.bounds},h.accepted,h.additional⟩

/-- Recover the same constructor from an already prepared body. The full
bound implies the expression bound, while arbitrary context predicates
require both proofs from the original admission. -/
theorem ofPrepared (ready : b.Prepared ctx.forReturn) (proof : Meets c b ready) :
    VerifiedParameters ctx c b := by
  obtain ⟨paid,full,extra⟩ := (CExpr.ResourceProof.return_iff _ _).mp ready.resources
  obtain ⟨accepted,additional⟩ := (ctx.admits_iff _).mp paid.admission
  refine ⟨⟨ready.domain,⟨{proof with bounds := ?_},accepted,additional⟩⟩,full,extra,proof.bounds⟩
  intro n
  exact ⟨Nat.le_trans (Nat.le_add_right _ 1) (proof.bounds n).1,
    Nat.le_trans (Nat.le_add_right _ (ds.map ScalarDecl.type).length) (proof.bounds n).2⟩

theorem extend_iff {q : Clause (ScalarDecl.Arguments ds) r.Value Unit Unit} :
    VerifiedParameters ctx (c.extend q) b ↔ VerifiedParameters ctx c b ∧ q (graph vs y) := by
  constructor
  · intro h
    obtain ⟨base,extra⟩ := Contracts.extend_iff.mp h.checked.toHolds
    exact ⟨ofPrepared h.prepared base,extra⟩
  · rintro ⟨h,extra⟩
    exact ofPrepared h.prepared (Contracts.extend_iff.mpr ⟨h.checked.toHolds,extra⟩)

theorem publish {p : CProgram.{0}} {slot : Nat} (h : VerifiedParameters ctx c b)
    (found : programFindFunc p slot = some h.definition) : Published p slot c :=
  ⟨_,_,_,_,_,h.prepared,found,h.checked.toHolds⟩

theorem published_iff {p : CProgram.{0}} {slot : Nat} {ready : b.Prepared ctx.forReturn}
    (found : programFindFunc p slot = some (.withParameters b ready)) :
    Published p slot c ↔ VerifiedParameters ctx c b :=
  (lookup_iff found).trans ⟨ofPrepared ready,fun h => h.checked.toHolds⟩

/-- A verified scalar definition can serve as a one-function library.
Its program requirement is checked on the derived activation bounds.
Choosing a signed entry for execution is a separate obligation. -/
theorem registry (h : VerifiedParameters ctx c b) (need : SourceRequirement)
    (fits : need ⟨h.definition.declaredTime⟩ ⟨h.definition.declaredMem⟩) :
    CProgram.ScalarRegistry
      {mods := [⟨[h.definition],[]⟩],main := 0,pool := [],
       requiresCost := need} := by
  have calls : h.definition.calls = [] := b.term.no_calls
  have nested : h.definition.nested = [] := exprNested_empty _ b.term.no_calls
  refine ⟨mkProgramMeetsSpec _ ⟨_,rfl⟩ ?_ ?_ ?_ ?_ ?_,?_,rfl,?_⟩
  · intro f member
    obtain rfl := List.mem_singleton.mp member
    exact h.executable
  · simp [ProgramCallsResolve,programCallsComputed,programFuncs,calls]
  · simp [ProgramNestedResolve,programNestedComputed,programFuncs,nested]
  · change need ⟨fun n => Nat.max 0 (h.definition.declaredTime n)⟩
      ⟨fun n => Nat.max 0 (h.definition.declaredMem n)⟩
    simpa only [Nat.zero_max] using fits
  · intro f member
    obtain rfl := List.mem_singleton.mp member
    trivial
  · intro f member
    obtain rfl := List.mem_singleton.mp member
    trivial
  · intro m member
    obtain rfl := List.mem_singleton.mp member
    rfl

end CFunc.VerifiedParameters
end LeanC

namespace LeanC
open Clight Contracts Contracts.Scalar CExpr.ComputesScalar

namespace CExpr.ComputesScalar

/-- Recover the exact expression of the source derivation, including conversions. -/
abbrev expression {scope : List Type} {ctx : ScopedDraft scope} {I : Type}
    {d : ScalarDecl} {x : I → d.Value} {e : CExpr (ScopedDraft scope) d.type}
    (_proof : ComputesScalar ctx d x e) := e

end CExpr.ComputesScalar

variable {ds : List ScalarDecl} {r : ScalarDecl} {J I : Type}
    {vs : J → ScalarDecl.Arguments ds} {y : J → r.Value}
    {limits : ScopedDraft (ds.map ScalarDecl.type)}
    {b : ScalarDecl.Body ds r vs y} {ready : b.Prepared limits.forReturn}
    {p : CProgram.{0}} {slot : Nat} {c : Spec ds r}
    {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}

/-- At the expression boundary the converted tuples select the domain.
Keep all semantic promises and give the whole call its own budget. -/
def Contracts.Scalar.atCall (c : Spec ds r) (tuple : I → ScalarDecl.Arguments ds)
    (time memory : Nat → Nat) : Spec ds r :=
  {c with requires := fun xs _ => ∃ i, tuple i = xs, time, memory}

/-- A scalar call retains the published contract and the exact invocation
in its caller. Checking the price list alone cannot establish coverage. -/
structure CExpr.VerifiedCall (c : Spec ds r)
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))
    (found : programFindFunc p slot = some (.withParameters b ready))
    (pick : I → J) (actual : ∀ i, vs (pick i) = scalarOperands args i)
    (time memory : Nat → Nat) : Prop where
  domain : Nonempty I
  published : Published p slot c
  linked : (applyParametersAt (p := p) slot b ready args pick actual found).Linked p
  accounted : (applyParametersAt (p := p) slot b ready args pick actual found).Accounted
  checked :
    let call := applyParametersAt (p := p) slot b ready args pick actual found
    let e := call.expression
    CContext.Satisfies caller (atCall c (scalarOperands args) time memory)
      (fun _ _ => False) (graph (scalarOperands args) call.result)
      (exprTimeCost e) (exprMemCost e) (e.operationCharges none)

/-- Exact obligations for a registered scalar call used as an operand.
The operand need not pay an enclosing return. Its own resources include
every argument, conversion, callee and dispatch. -/
theorem Contracts.Scalar.call_iff [Nonempty I]
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))
    (found : programFindFunc p slot = some (.withParameters b ready))
    (pub : Published p slot c) (linked : ∀ j, (args j).2.2.Linked p)
    (pick : I → J) (actual : ∀ i, vs (pick i) = scalarOperands args i)
    (time memory : Nat → Nat) :
    let call := applyParametersAt (p := p) slot b ready args pick actual found
    let runs := graph (scalarOperands args) call.result
    let e := call.expression
    CExpr.VerifiedCall (p := p) c args found pick actual time memory ↔
      call.Accounted ∧ CExpr.ResourceProof caller e ∧
      (∀ n, exprTimeFn e n ≤ time n ∧ exprMemFn e n ≤ memory n) ∧
      ∀ q ∈ c.extensions, q runs := by
  intro call runs e
  constructor
  · rintro ⟨_,_,_,covered,h⟩
    exact ⟨covered,.ofAdmission ((caller.admits_iff _).mpr ⟨h.accepted,h.additional⟩),
      h.bounds,h.extensions⟩
  · rintro ⟨covered,paid,bounds,clauses⟩
    have selected := (specialize_iff args found pub pick actual).mpr clauses
    obtain ⟨base,extra⟩ := (caller.admits_iff _).mp paid.admission
    exact ⟨inferInstance,pub,(invoke args found pub linked pick actual).1,covered,
      ⟨{selected with bounds := bounds},base,extra⟩⟩

end LeanC

namespace LeanC.Contracts.Scalar
open LeanC.Clight LeanC.CExpr.ComputesScalar LeanC.Native.IntegerCall
variable {ds : List ScalarDecl} {r : ScalarDecl} {I : Type}
    {p : CProgram.{0}} {slot : Nat} {c : Spec ds r}
    {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))

/-- Upper bounds for a call, computed from the converted arguments and
the published activation bounds. Dispatch contributes one unit of work. -/
def invocationTime (c : Spec ds r) (n : Nat) :=
  (List.ofFn fun j => exprTimeFn (args j).2.1 n).sum + c.time n + 1

def invocationMemory (c : Spec ds r) (n : Nat) :=
  (List.ofFn fun j => exprMemFn (args j).2.1 n).foldr Nat.max (c.memory n)

/-- Data needed to compute a call through a published contract. The
provider chooses an input witness for each admissible tuple once. -/
structure Binding (p : CProgram.{0}) (slot : Nat) (c : Spec ds r) where
  J : Type
  vs : J → ScalarDecl.Arguments ds
  y : J → r.Value
  limits : ScopedDraft (ds.map ScalarDecl.type)
  body : ScalarDecl.Body ds r vs y
  ready : body.Prepared limits.forReturn
  found : programFindFunc p slot = some (.withParameters body ready)
  published : Published p slot c
  select : ∀ xs, c.requires xs () → {j : J // vs j = xs}

/-- Publication suffices for existence. To execute a binding the provider
supplies the data directly, without this use of choice. -/
theorem Published.hasBinding (pub : Published p slot c) : Nonempty (Binding p slot c) := by
  obtain ⟨J,vs,y,limits,b,ready,found,meets⟩ := pub
  have pick (xs) (ok : c.requires xs ()) : ∃ j, vs j = xs := by
    obtain ⟨_,⟨j,rfl⟩,same,_⟩ := meets.covers _ _ ok
    exact ⟨j,same⟩
  exact ⟨⟨J,vs,y,limits,b,ready,found,(lookup_iff found).mpr meets,
    fun xs ok => ⟨Classical.choose (pick xs ok), Classical.choose_spec (pick xs ok)⟩⟩⟩

namespace Binding

/-- Reuse the selector and body whenever lookup preserves the definition. -/
def transport {q : CProgram.{0}} {next : Nat} (f : Binding p slot c)
    (same : programFindFunc p slot = programFindFunc q next) : Binding q next c :=
  { f with found := same.symm.trans f.found, published := (Published.transport same).mp f.published }

variable (f : Binding p slot c) (allowed : ∀ i, c.requires (scalarOperands args i) ())

def pick (i : I) := (f.select (scalarOperands args i) (allowed i)).val

theorem actual (i : I) : f.vs (f.pick args allowed i) = scalarOperands args i :=
  (f.select _ (allowed i)).property

/-- Use the registered body and the original typed call constructor. -/
abbrev call := applyParametersAt (p := p) slot f.body f.ready args
  (f.pick args allowed) (f.actual args allowed) f.found

/-- The same cost and clause check applies to every supplied selector. -/
theorem verify [Nonempty I] (f : Binding p slot c)
    (allowed : ∀ i, c.requires (scalarOperands args i) ())
    (stable : ∀ q ∈ c.extensions, Hereditary q)
    (linked : ∀ j, (args j).2.2.Linked p)
    (priced : ∀ j, (args j).2.2.Accounted)
    (accept : ∀ t m, (∀ n, t.val n ≤ invocationTime args c n ∧
      m.val n ≤ invocationMemory args c n) → caller.requiresCost t m)
    (extra : ∀ f : CFunc.{0}, ∀ h : programFindFunc p slot = some f,
      ∀ sign : f.signature = CFunctionType (ScalarDecl.parameters ds) false r.type,
      let binding : callResolves p slot _ f.declaredTime f.declaredMem := ⟨f,h,sign,rfl,rfl⟩
      f.Accounted caller slot ∧ caller.requiresResources
        ((f.invoke binding.ref sign (parameterTerms id ds (fun j => (args j).2.1))).operationCharges none)) :
    CExpr.VerifiedCall (p := p) c args f.found (f.pick args allowed) (f.actual args allowed)
      (invocationTime args c) (invocationMemory args c) := by
  have meets := (lookup_iff f.found).mp f.published
  apply (call_iff args f.found f.published linked (f.pick args allowed) (f.actual args allowed) _ _).mpr
  let e := (f.call args allowed).expression
  have bounds (n : Nat) : exprTimeFn e n ≤ invocationTime args c n ∧
      exprMemFn e n ≤ invocationMemory args c n := by
    simp only [e,exprTimeFn,exprMemFn,invocationTime,invocationMemory]
    rw [parameterTerms_map (decl := id) (ks := ds) (fun j => (args j).2.1) (fun t => exprTimeFn t n),
      parameterTerms_map (decl := id) (ks := ds) (fun j => (args j).2.1) (fun t => exprMemFn t n)]
    refine ⟨Nat.succ_le_succ (Nat.add_le_add_left (meets.bounds n).1 _),?_⟩
    generalize List.ofFn _ = cells
    induction cells with
    | nil => exact (meets.bounds n).2
    | cons x xs ih => exact max_mono (Nat.le_refl _) ih
  obtain ⟨cost,other⟩ := extra _ f.found rfl
  refine ⟨⟨allArgs_iff.mpr priced,cost 0⟩,.ofAdmission ((caller.admits_iff e).mpr
    ⟨accept _ _ bounds,other⟩),bounds,?_⟩
  intro q hq
  exact stable q hq _ _ (selected_run (y := f.y) (f.pick args allowed) (f.actual args allowed)) (meets.extensions q hq)

end Binding

/-- Use a published contract without supplying a body or a reindexing.
A context can check a common envelope for every compatible definition.
Additional resource models still have to cover the actual definition
and invocation. Hereditary clauses survive the choice of actual tuples. -/
theorem Published.importCall [Nonempty I] (pub : Published p slot c)
    (allowed : ∀ i, c.requires (scalarOperands args i) ())
    (stable : ∀ q ∈ c.extensions, Hereditary q)
    (linked : ∀ j, (args j).2.2.Linked p)
    (priced : ∀ j, (args j).2.2.Accounted)
    (accept : ∀ t m, (∀ n, t.val n ≤ invocationTime args c n ∧
      m.val n ≤ invocationMemory args c n) → caller.requiresCost t m)
    (extra : ∀ f : CFunc.{0}, ∀ h : programFindFunc p slot = some f,
      ∀ sign : f.signature = CFunctionType (ScalarDecl.parameters ds) false r.type,
      let binding : callResolves p slot _ f.declaredTime f.declaredMem := ⟨f,h,sign,rfl,rfl⟩
      f.Accounted caller slot ∧ caller.requiresResources
        ((f.invoke binding.ref sign (parameterTerms id ds (fun j => (args j).2.1))).operationCharges none)) :
    ∃ (J : Type) (vs : J → ScalarDecl.Arguments ds) (y : J → r.Value)
      (limits : ScopedDraft (ds.map ScalarDecl.type)) (b : ScalarDecl.Body ds r vs y)
      (ready : b.Prepared limits.forReturn)
      (found : programFindFunc p slot = some (.withParameters b ready))
      (pick : I → J) (actual : ∀ i, vs (pick i) = scalarOperands args i),
      CExpr.VerifiedCall (p := p) c args found pick actual
        (invocationTime args c) (invocationMemory args c) := by
  obtain ⟨f⟩ := pub.hasBinding
  exact ⟨_,_,_,_,_,_,f.found,f.pick args allowed,f.actual args allowed,
    f.verify args allowed stable linked priced accept extra⟩

end LeanC.Contracts.Scalar
