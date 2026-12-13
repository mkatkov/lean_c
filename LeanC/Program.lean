import LeanC.Context
import LeanC.Func
import LeanC.Modules
import LeanC.Construction
import LeanC.CallUsage

/-!
The flat function list is a positional registry. Traversal follows typed
arguments and reads the reference slot from every call. The program checks
entry, executable definitions, body and callee bounds and source requirements.
-/

namespace LeanC

structure CProgram where
  (mods : List CModule.{u})
  (main : Nat)
  (pool : List LiteralPoolEntry)
  (requiresCost : SourceRequirement := fun _ _ => True)

/-- All funcs in all modules (flat registry for call resolution). -/
def programFuncs (p : CProgram) : List CFunc :=
  p.mods.flatMap (fun m => m.funcs)

/-- A lookup has at most one result, regardless of equal function bodies. -/
def programFindFunc (p : CProgram) (slot : Nat) : Option CFunc :=
  (programFuncs p)[slot]?

theorem programFindFunc_unique {p : CProgram} {slot : Nat} {f g : CFunc}
    (a : programFindFunc p slot = some f) (b : programFindFunc p slot = some g) : f = g :=
  Option.some.inj (a.symm.trans b)

/-- Worst declared time across the whole program (N1 parametric:
pointwise `max` at input size `n`). -/
def programWorstTime (p : CProgram) : Nat → Nat :=
  fun n => (programFuncs p).foldl (fun acc f => Nat.max acc (f.declaredTime n)) 0

/-- Worst declared mem across the whole program (N1 parametric). -/
def programWorstMem (p : CProgram) : Nat → Nat :=
  fun n => (programFuncs p).foldl (fun acc f => Nat.max acc (f.declaredMem n)) 0

/-- Static pool footprint (`sum cells`, see Fix 2 `poolCells`). -/
def programPoolCells (p : CProgram) : Nat :=
  (p.pool.map (fun e => e.cells)).sum

/-- Only the function at the referenced position can discharge this obligation. -/
def callResolves (p : CProgram) (slot : Nat) (signature : Type) (dt dm : Nat → Nat) : Prop :=
  ∃ f, programFindFunc p slot = some f ∧ funcMatchesCall f signature dt dm

/-- Program resolution reconstructs the same typed reference in the
global declaration list, even if the caller also has local entries. -/
def callResolves.ref {p : CProgram} {slot : Nat} {α : Type} [IsPointedCType α]
    {dt dm : Nat → Nat} (h : callResolves p slot α dt dm) :
    CVarRef (ScopedDraft ((programFuncs p).map CFunc.signature)) α := by
  refine ⟨slot,?_⟩
  obtain ⟨f,lookup,same,_⟩ := h
  change ((programFuncs p).map CFunc.signature)[slot]? = some α
  unfold programFindFunc at lookup
  rw [List.getElem?_map,lookup,← same]
  rfl

theorem callResolves.signature_eq {p : CProgram} {slot : Nat} {α : Type}
    {dt dm : Nat → Nat} {f : CFunc} (h : callResolves p slot α dt dm)
    (found : programFindFunc p slot = some f) : f.signature = α := by
  obtain ⟨g,lookup,same,_⟩ := h
  exact (congrArg CFunc.signature (programFindFunc_unique found lookup)).trans same

/-- Collect the explicit call nodes in every stored function body. This
also visits a callee's body when it appears elsewhere in the registry. -/
def programCallsComputed (p : CProgram) : List CallSite :=
  (programFuncs p).flatMap (fun f => f.calls)

/-- P1-A3 nested obligations computed (D12 existence-only): `flatMap`
over stored `CFunc.nested` (`exprNested` traversal). -/
def programNestedComputed (p : CProgram) : List Nat :=
  (programFuncs p).flatMap (fun f => f.nested)

def ProgramCallsResolve (p : CProgram) : Prop :=
  ∀ s ∈ programCallsComputed p, callResolves p s.slot s.signature s.declaredTime s.declaredMem

def ProgramNestedResolve (p : CProgram) : Prop :=
  ∀ slot ∈ programNestedComputed p, ∃ f, programFindFunc p slot = some f

/-- A stored call returns the value of a particular checked definition.
Equal signatures and equal costs alone cannot identify that value. -/
def CFunc.linkedIn (p : CProgram.{u}) : CFunc.{u} → Prop
  | @CFunc.withCall _ _ _ body _ _ ref _ _ =>
    programFindFunc p ref.toNat = some (mkFuncWithBody (params := .nil) .mk body)
  | _ => True

theorem CFunc.linkedIn_of_no_calls {p : CProgram.{u}} {f : CFunc.{u}}
    (none : f.calls = []) : f.linkedIn p := by
  cases f with
  | withCall => contradiction
  | _ => trivial

theorem programLinksOfNoCalls {p : CProgram} (none : programCallsComputed p = []) :
    ∀ f ∈ programFuncs p, f.linkedIn p := by
  intro f member
  apply CFunc.linkedIn_of_no_calls
  apply List.eq_nil_iff_forall_not_mem.mpr
  intro site used
  have present : site ∈ programCallsComputed p := List.mem_flatMap.mpr ⟨f,member,used⟩
  rw [none] at present
  contradiction

/-- Every position carries a source definition. A registry used only for
cost analysis cannot become an executable program by resolving its calls. -/
structure ProgramMeetsSpec (p : CProgram) : Prop where
  defined : ∀ f ∈ programFuncs p, f.Executable
  cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩
  mainExists : ∃ f, programFindFunc p p.main = some f
  allBodiesFit : ∀ f ∈ programFuncs p,
    (∀ n, f.bodyTime n ≤ f.declaredTime n) ∧ (∀ n, f.bodyMem n ≤ f.declaredMem n)
  linked : ∀ f ∈ programFuncs p, f.linkedIn p
  callsResolve : ProgramCallsResolve p
  nestedResolve : ProgramNestedResolve p
  worstCovers : ∀ f ∈ programFuncs p, ∀ n,
    f.declaredTime n ≤ programWorstTime p n ∧ f.declaredMem n ≤ programWorstMem p n

/-- `foldl max` only grows: starting `acc` is below the fold
(N1 parametric at input size `n`). -/
theorem foldl_max_ge_acc_time (l : List CFunc) (acc n : Nat) :
    acc ≤ l.foldl (fun a g => Nat.max a (g.declaredTime n)) acc := by
  induction l generalizing acc with
  | nil => exact Nat.le_refl _
  | cons g gs ih =>
    simp only [List.foldl_cons]
    exact Nat.le_trans (Nat.le_max_left _ _) (ih _)

/-- Every member is below the `foldl max` envelope (pointwise at `n`). -/
theorem mem_le_foldl_max_time {f : CFunc} {l : List CFunc} {acc n : Nat}
    (h : f ∈ l) : f.declaredTime n ≤ l.foldl (fun a g => Nat.max a (g.declaredTime n)) acc := by
  induction l generalizing acc with
  | nil => simp at h
  | cons g gs ih =>
    simp only [List.mem_cons] at h
    simp only [List.foldl_cons]
    cases h with
    | inl heq =>
      subst heq
      exact Nat.le_trans (Nat.le_max_right _ _) (foldl_max_ge_acc_time _ _ _)
    | inr hmem => exact ih hmem

theorem foldl_max_ge_acc_mem (l : List CFunc) (acc n : Nat) :
    acc ≤ l.foldl (fun a g => Nat.max a (g.declaredMem n)) acc := by
  induction l generalizing acc with
  | nil => exact Nat.le_refl _
  | cons g gs ih =>
    simp only [List.foldl_cons]
    exact Nat.le_trans (Nat.le_max_left _ _) (ih _)

theorem mem_le_foldl_max_mem {f : CFunc} {l : List CFunc} {acc n : Nat}
    (h : f ∈ l) : f.declaredMem n ≤ l.foldl (fun a g => Nat.max a (g.declaredMem n)) acc := by
  induction l generalizing acc with
  | nil => simp at h
  | cons g gs ih =>
    simp only [List.mem_cons] at h
    simp only [List.foldl_cons]
    cases h with
    | inl heq =>
      subst heq
      exact Nat.le_trans (Nat.le_max_right _ _) (foldl_max_ge_acc_mem _ _ _)
    | inr hmem => exact ih hmem

/-- Worst envelope covers every func by construction (`foldl max`,
pointwise at `n`). -/
theorem programWorstCovers (p : CProgram) :
    ∀ f ∈ programFuncs p, ∀ n,
      f.declaredTime n ≤ programWorstTime p n ∧ f.declaredMem n ≤ programWorstMem p n := by
  intro f hf n
  constructor
  · show f.declaredTime n ≤ (programFuncs p).foldl _ 0
    exact mem_le_foldl_max_time hf
  · show f.declaredMem n ≤ (programFuncs p).foldl _ 0
    exact mem_le_foldl_max_mem hf

/-- Compare the declared cost maxima, supplied pool footprint and supplied
stack usage with the device limits at input size `n`. -/
def programFitsDevice (p : CProgram) (d : DeviceSpec) (n stackCells : Nat) : Bool :=
  fitsBudget d (programWorstTime p n) (programWorstMem p n)
    (programPoolCells p) stackCells

theorem programFitsDevice_true {p : CProgram} {d : DeviceSpec} {n sc : Nat}
    (h : programFitsDevice p d n sc = true) :
    programWorstTime p n ≤ d.maxCycles ∧ programWorstMem p n ≤ d.sram ∧
      programPoolCells p ≤ d.flash ∧ sc ≤ d.stack := by
  simp only [programFitsDevice] at h
  exact fitsBudget_true h

/-- Charges are derived once from the stored body. -/
theorem mkProgramMeetsSpec (p : CProgram)
    (hmain : ∃ f, programFindFunc p p.main = some f)
    (definitions : ∀ f ∈ programFuncs p, f.Executable)
    (hcalls : ProgramCallsResolve p)
    (hnested : ProgramNestedResolve p)
    (cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩ := by exact sourceCosts)
    (linked : ∀ f ∈ programFuncs p, f.linkedIn p := by exact programLinksOfNoCalls rfl) :
    ProgramMeetsSpec p :=
  { defined := definitions, cost := cost, mainExists := hmain, linked := linked,
    allBodiesFit := fun f _ => f.bodyLeDeclared, callsResolve := hcalls,
    nestedResolve := hnested, worstCovers := programWorstCovers p }

/-- This holds for any registered position, including unreachable functions. -/
theorem ProgramMeetsSpec.definition {p : CProgram} (h : ProgramMeetsSpec p)
    {slot : Nat} {f : CFunc} (found : programFindFunc p slot = some f) : f.Executable :=
  h.defined _ (List.mem_of_getElem? found)

/-- A cost-only entry rules out a program proof even if its declared costs
cover the expression and all its calls resolve. -/
theorem measured_no_program {p : CProgram} {slot : Nat}
    {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    {prototype : CFunctionType params false α} {body : CExpr Γ α} {dt dm hle}
    (found : programFindFunc p slot = some (measureFunc prototype body dt dm hle)) :
    ¬ ProgramMeetsSpec p := by
  intro h
  cases h.definition found

/-- Both source bounds cover each registered body. -/
theorem ProgramMeetsSpec.usage {p : CProgram} (h : ProgramMeetsSpec p)
    {f : CFunc} (member : f ∈ programFuncs p) (n : Nat) :
    (f.usage n).Fits (programWorstTime p n) (programWorstMem p n) :=
  (f.usage_fits n).relax (h.worstCovers f member n).1 (h.worstCovers f member n).2

/-- Resolution gives a unique registry entry for every
represented call, with the original slot type and both resource obligations. -/
theorem ProgramCallsResolve.call_binding {p : CProgram} (valid : ProgramCallsResolve p)
    {caller : CFunc} (member : caller ∈ programFuncs p) {site : CallSite}
    (used : site ∈ caller.calls) :
    ∃ f, programFindFunc p site.slot = some f ∧
      funcMatchesCall f site.signature site.declaredTime site.declaredMem ∧
      ∀ g, programFindFunc p site.slot = some g → g = f := by
  obtain ⟨f,found,agrees⟩ := valid site
    (List.mem_flatMap.mpr ⟨caller,member,used⟩)
  exact ⟨f,found,agrees,fun _ lookup => programFindFunc_unique lookup found⟩

/-- Two calls at the same position must carry the same prototype and
declared bounds, even when they occur in different bodies or arguments. -/
theorem ProgramCallsResolve.same_slot {p : CProgram} (valid : ProgramCallsResolve p)
    {a b : CallSite} (ha : a ∈ programCallsComputed p) (hb : b ∈ programCallsComputed p)
    (same : a.slot = b.slot) : a = b := by
  obtain ⟨f,fa,sa,ta,ma⟩ := valid a ha
  obtain ⟨g,gb,sb,tb,mb⟩ := valid b hb
  rw [same] at fa
  obtain rfl := programFindFunc_unique fa gb
  cases a
  cases b
  congr 1
  · exact sa.symm.trans sb
  · exact ta.symm.trans tb
  · exact ma.symm.trans mb

theorem ProgramMeetsSpec.call_binding {p : CProgram} (valid : ProgramMeetsSpec p)
    {caller : CFunc} (member : caller ∈ programFuncs p) {site : CallSite}
    (used : site ∈ caller.calls) :
    ∃ f, programFindFunc p site.slot = some f ∧
      funcMatchesCall f site.signature site.declaredTime site.declaredMem ∧
      ∀ g, programFindFunc p site.slot = some g → g = f :=
  valid.callsResolve.call_binding member used

theorem ProgramMeetsSpec.same_slot {p : CProgram} (valid : ProgramMeetsSpec p)
    {a b : CallSite} (ha : a ∈ programCallsComputed p) (hb : b ∈ programCallsComputed p)
    (same : a.slot = b.slot) : a = b :=
  valid.callsResolve.same_slot ha hb same

namespace CProgram
open Clight

/-- A closed registry of expression definitions, with the source entry
fixed by lookup. These bodies require no global data or external callees.
Both the program and its modules must therefore declare empty pools. -/
structure ClosedExpressions (p : CProgram.{u}) {e : CExpr DraftCtx CInt32Type}
    (b : CFunc.Body.{u} [] e) : Prop where
  bodies : ∀ f ∈ programFuncs p, f.ClosedExpression
  entry : programFindFunc p p.main = some (mkFuncWithBody (params := .nil) .mk b)
  signed : b.decl = .integer (.fixed .s32)
  pool : p.pool = []
  modules : ∀ m ∈ p.mods, m.pool = []
  cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩

variable {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type} {b : CFunc.Body.{u} [] e}

theorem prepareExpressions (p : CProgram.{u}) (b : CFunc.Body.{u} [] e)
    (bodies : ∀ f ∈ programFuncs p, f.ClosedExpression := by
      intro f member
      refine of_decide_eq_true ((List.all_eq_true
        (p := fun g : CFunc => decide g.ClosedExpression)).mp ?_ f member)
      rfl)
    (modules : ∀ m ∈ p.mods, m.pool = [] := by
      intro m member
      refine List.isEmpty_iff.mp ((List.all_eq_true
        (p := fun x : CModule => x.pool.isEmpty)).mp ?_ m member)
      rfl)
    (entry : programFindFunc p p.main = some (mkFuncWithBody (params := .nil) .mk b) := by rfl)
    (signed : b.decl = .integer (.fixed .s32) := by rfl)
    (pool : p.pool = [] := by rfl)
    (cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩ := by exact sourceCosts) :
    p.ClosedExpressions b :=
  ⟨bodies,entry,signed,pool,modules,cost⟩

theorem ClosedExpressions.spec (h : p.ClosedExpressions b) : ProgramMeetsSpec p := by
  refine mkProgramMeetsSpec p ⟨_,h.entry⟩ (fun f member => (h.bodies f member).facts.1) ?_ ?_ h.cost
    (fun f member => CFunc.linkedIn_of_no_calls (h.bodies f member).facts.2.1)
  · intro s used
    obtain ⟨f,member,call⟩ := List.mem_flatMap.mp used
    rw [(h.bodies f member).facts.2.1] at call
    contradiction
  · intro slot used
    obtain ⟨f,member,call⟩ := List.mem_flatMap.mp used
    rw [(h.bodies f member).facts.2.2] at call
    contradiction

/-- The exit value comes from the prepared body at the entry slot. -/
def ClosedExpressions.result (h : p.ClosedExpressions b) (i : b.inputs) : Int :=
  cast (congrArg ScalarDecl.Value h.signed) (b.value i)

namespace ClosedExpressions
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {slot : Nat} {body : CFunc.Body.{u} [] term}

/-- Lookup fixes the implementation, even when two bodies have the
same prototype. Reuse the registry's typed reference for the invocation. -/
theorem binding (found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body)) :
    callResolves p slot (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type)
      (CFunc.returnWork term) (CFunc.returnCells term) := by
  refine ⟨_,found,?_,rfl,rfl⟩
  cases body with
  | @integer _ _ sz sg => cases sz <;> cases sg <;> rfl
  | floating | scalar => rfl

def invocation (found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body)) :
    CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) body.decl.type :=
  (mkFuncWithBody (params := .nil) .mk body).invoke (binding found).ref
    ((binding found).signature_eq found) (fun i => Fin.elim0 i)

/-- The caller supplies its own context. The program budget alone cannot
authorize dispatch or justify the caller's prices for a registered body. -/
structure PreparedCall (_h : p.ClosedExpressions b)
    (ctx : ScopedDraft ((programFuncs p).map CFunc.signature)) (slot : Nat)
    (body : CFunc.Body.{u} [] term) : Prop where
  found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body)
  resources : CExpr.ResourceProof ctx (invocation found)
  accounted : (mkFuncWithBody (params := .nil) .mk body).Accounted ctx slot

theorem prepareCall (h : p.ClosedExpressions b)
    (ctx : ScopedDraft ((programFuncs p).map CFunc.signature)) (slot : Nat)
    (body : CFunc.Body.{u} [] term)
    (found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body) := by rfl)
    (resources : CExpr.ResourceProof ctx (invocation found) := by exact sourceResources)
    (accounted : (mkFuncWithBody (params := .nil) .mk body).Accounted ctx slot := by exact sourceCosts) :
    h.PreparedCall ctx slot body :=
  ⟨found,resources,accounted⟩

variable {R : Type} [CResourceType R] [CResource R]

/-- Derive prices from every installed body. A registered call is priced
from the body even when the base model assigns no cost to callees. -/
def prices (h : p.ClosedExpressions b) (base : SourceCharges R) : SourceCharges R :=
  {base with invoke := fun scope site =>
    match found : programFindFunc p site.slot with
    | some f => f.price (h.spec.defined _ (List.mem_of_getElem? found)) base
    | none => base.invoke scope site}

private theorem lookupPrice (h : p.ClosedExpressions b) (base : SourceCharges R)
    {f : CFunc.{u}} (found : programFindFunc p slot = some f) (ok : f.Executable)
    (scope : List Type) :
    (h.prices base).invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ = f.price ok base := by
  unfold prices
  dsimp only
  split
  · next eq => cases programFindFunc_unique found eq; rfl
  · next eq => rw [found] at eq; contradiction

namespace PreparedCall
variable {h : p.ClosedExpressions b}

theorem costs (c : h.PreparedCall ctx slot body) (n : Nat) :
    exprTimeFn (invocation c.found) n = exprTimeFn term n + 2 ∧
    exprMemFn (invocation c.found) n = exprMemFn term n := by
  change 0 + (exprTimeFn term n + 1) + 1 = _ ∧ exprMemFn term n + 0 = _
  rw [Nat.zero_add]
  exact ⟨rfl,rfl⟩

/-- Each path through the selected body incurs one return and one
dispatch. No parameter cells are added to a nullary call. -/
theorem usage (c : h.PreparedCall ctx slot body) {n t m : Nat} (path : term.usage n t m) :
    (invocation c.found).usage n (t+2) m := by
  have run := (mkFuncWithBody (params := .nil) .mk body).invoke_usage
    (binding c.found).ref ((binding c.found).signature_eq c.found) (fun i => Fin.elim0 i)
    (times := fun _ => 0) (cells := fun _ => 0)
    (fun i => Fin.elim0 i) (n := n) (t := t+1) (m := m) ⟨t,m,path,rfl,rfl⟩
  simp only [List.ofFn_zero,List.sum_nil,List.foldr_nil,Nat.zero_add] at run
  exact run

/-- The selected evaluation fixes a single source charge at every
size. The invocation bound may also cover other, more expensive arms. -/
theorem selectedPath (c : h.PreparedCall ctx slot body) (i : body.inputs) :
    let call := invocation c.found
    (∀ x, body.Evaluates (body.bindings i) x ↔ x = body.value i) ∧
    ∃ work, ∀ n, body.pathCost (body.bindings i) n = CExpr.Usage.exactCost work 0 ∧
      call.usage n (work+2) 0 ∧ work+2 ≤ exprTimeFn call n ∧ exprMemFn call n = 0 := by
  intro call
  obtain ⟨result,w,path⟩ := body.activation (params := .nil) .mk i
  refine ⟨result,w,fun n => ?_⟩
  have selected : body.pathCost (body.bindings i) n w 0 := by
    rw [(path n).1]
    exact ⟨rfl,rfl⟩
  have charged := c.usage (body.pathCost_subset selected)
  exact ⟨(path n).1,charged,((call.usage_fits n).2 charged).1,
    (c.costs n).2.trans (path n).2.2.2⟩

/-- Repricing the registry is exact since each registered expression is
call-free. The original caller obligations are preserved by limiting. -/
theorem price (c : h.PreparedCall ctx slot body) (base : SourceCharges R) :
    let f := mkFuncWithBody (params := .nil) .mk body
    (h.prices base).invoke ((programFuncs p).map CFunc.signature)
      ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ = f.price .defined (h.prices base) := by
  intro f
  rw [lookupPrice h base c.found .defined]
  have none : exprCalls term = [] := (h.bodies _ (List.mem_of_getElem? c.found)).facts.2.1
  exact congrArg (fun x => CResource.seqCombine x (base.returning 0))
    (term.resource_no_calls base (h.prices base).invoke none).symm

theorem limiting_iff (c : h.PreparedCall ctx slot body) (base : SourceCharges R)
    (law : SourceLaw R) (limit : R) :
    h.PreparedCall (ctx.limiting (h.prices base) law limit) slot body ↔
      law.covers ((invocation c.found).operationCharges none (h.prices base)) limit := by
  refine ⟨fun next => next.resources.additional.2,fun fits => ⟨c.found,
    .derive c.resources.accepted ⟨c.resources.additional,fits⟩,c.accounted,?_⟩⟩
  rw [c.price base]
  exact law.refl _

/-- Only the registered function is called. The scope contains globals
and contributes zero parameter cells to the caller's own return. -/
abbrev Returning (c : h.PreparedCall ctx slot body) :=
  CExpr.ResourceProof (ctx.forActivation 0) (invocation c.found)

def store (c : h.PreparedCall ctx slot body) (ready : c.Returning) : CFunc.{u} :=
  .withCall body ctx (binding c.found).ref ready c.accounted

theorem stored_cost (c : h.PreparedCall ctx slot body) (ready : c.Returning) (n : Nat) :
    (c.store ready).declaredTime n = exprTimeFn term n + 3 ∧
    (c.store ready).declaredMem n = exprMemFn term n :=
  ⟨congrArg Nat.succ (c.costs n).1,(c.costs n).2⟩

/-- Price the caller in a fresh model without trusting its default
price for an invocation. The result agrees with the registry lookup. -/
theorem stored_price (c : h.PreparedCall ctx slot body) (ready : c.Returning)
    (base : SourceCharges R) :
    (c.store ready).price .caller base =
      SourceCosts.activation ((invocation c.found).operationCharges none) 0 (h.prices base) := by
  let f := mkFuncWithBody (params := .nil) .mk body
  have eq := lookupPrice h base c.found .defined ((programFuncs p).map CFunc.signature)
  have sig : f.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false
      body.decl.type := (binding c.found).signature_eq c.found
  change (h.prices base).invoke _ ⟨slot,f.signature,_,_⟩ = f.price .defined base at eq
  rw [sig] at eq
  exact congrArg (fun x => CResource.seqCombine
    (CResource.seqCombine x base.dispatch) (base.returning 0)) eq.symm

theorem stored_path (c : h.PreparedCall ctx slot body) (ready : c.Returning) (i : body.inputs) :
    ∃ work, ∀ n, body.pathCost (body.bindings i) n = CExpr.Usage.exactCost work 0 ∧
      (c.store ready).usage n (work+3) 0 ∧ work+3 ≤ (c.store ready).declaredTime n := by
  obtain ⟨_,w,path⟩ := c.selectedPath i
  exact ⟨w,fun n => ⟨(path n).1,⟨_,(path n).2.1,rfl⟩,Nat.succ_le_succ (path n).2.2.1⟩⟩

/-- Keep the declaration order in all earlier modules. The caller
gets a fresh position following every declaration it can reference. -/
def extend (c : h.PreparedCall ctx slot body) (ready : c.Returning) : CProgram.{u} :=
  { p with mods := p.mods ++ [⟨[c.store ready],[]⟩], main := (programFuncs p).length }

theorem extended (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    programFuncs (c.extend ready) = programFuncs p ++ [c.store ready] := by
  simp [programFuncs,extend]

theorem envelope (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    programWorstTime (c.extend ready) = (fun n => max (programWorstTime p n) (exprTimeFn term n + 3)) ∧
    programWorstMem (c.extend ready) = (fun n => max (programWorstMem p n) (exprMemFn term n)) := by
  constructor <;> funext n
  · rw [programWorstTime,extended,List.foldl_append,List.foldl_cons,List.foldl_nil,(c.stored_cost ready n).1]
    rfl
  · rw [programWorstMem,extended,List.foldl_append,List.foldl_cons,List.foldl_nil,(c.stored_cost ready n).2]
    rfl

theorem preserved (c : h.PreparedCall ctx slot body) (ready : c.Returning)
    {j : Nat} {f : CFunc.{u}} (atSlot : programFindFunc p j = some f) :
    programFindFunc (c.extend ready) j = some f := by
  unfold programFindFunc at *
  rw [extended,List.getElem?_append_left (List.getElem?_eq_some_iff.mp atSlot).choose]
  exact atSlot

theorem installed (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    programFindFunc (c.extend ready) (c.extend ready).main = some (c.store ready) := by
  unfold programFindFunc
  rw [extended]
  change (programFuncs p ++ _)[(programFuncs p).length]? = _
  rw [List.getElem?_append_right (Nat.le_refl _),Nat.sub_self]
  rfl

/-- Admission as the program entry additionally checks the return
type and the full program's original requirements after insertion. -/
structure Entry (c : h.PreparedCall ctx slot body) : Prop where
  ready : c.Returning
  signed : body.decl = .integer (.fixed .s32)
  cost : p.requiresCost ⟨programWorstTime (c.extend ready)⟩ ⟨programWorstMem (c.extend ready)⟩

variable {c : h.PreparedCall ctx slot body}

theorem enter (c : h.PreparedCall ctx slot body)
    (ready : c.Returning := by exact sourceResources)
    (signed : body.decl = .integer (.fixed .s32) := by rfl)
    (cost : p.requiresCost ⟨programWorstTime (c.extend ready)⟩ ⟨programWorstMem (c.extend ready)⟩ :=
      by exact sourceCosts) : c.Entry :=
  ⟨ready,signed,cost⟩

/-- Adding a resource checks both the invocation and the complete
activation. No monotonicity of a user-defined sequence is assumed. -/
theorem Entry.limiting_iff (a : c.Entry) (base : SourceCharges R) (law : SourceLaw R) (limit : R) :
    (∃ next : h.PreparedCall (ctx.limiting (h.prices base) law limit) slot body, next.Entry) ↔
      law.covers ((invocation c.found).operationCharges none (h.prices base)) limit ∧
      law.covers ((c.store a.ready).price .caller base) limit := by
  rw [c.stored_price a.ready base]
  constructor
  · rintro ⟨next,ok⟩
    exact ⟨next.resources.additional.2,ok.ready.additional.2.2⟩
  · rintro ⟨call,full⟩
    have next := (c.limiting_iff base law limit).mpr call
    have ready : next.Returning := .derive a.ready.accepted
      ⟨⟨a.ready.additional.1,call⟩,a.ready.additional.2,full⟩
    refine ⟨next,ready,a.signed,?_⟩
    have cost := a.cost
    rw [(c.envelope a.ready).1,(c.envelope a.ready).2] at cost
    rw [(next.envelope ready).1,(next.envelope ready).2]
    exact cost

theorem Entry.spec (a : c.Entry) : ProgramMeetsSpec (c.extend a.ready) := by
  refine mkProgramMeetsSpec _ ⟨_,c.installed a.ready⟩ ?_ ?_ ?_ a.cost ?_
  · intro f member
    rw [extended,List.mem_append,List.mem_singleton] at member
    rcases member with old | rfl
    · exact h.spec.defined _ old
    · exact .caller
  · intro site used
    obtain ⟨f,member,called⟩ := List.mem_flatMap.mp used
    rw [extended,List.mem_append,List.mem_singleton] at member
    rcases member with old | rfl
    · rw [(h.bodies _ old).facts.2.1] at called
      contradiction
    · have eq : site = ⟨slot, CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type,
          CFunc.returnWork term,CFunc.returnCells term⟩ := List.mem_singleton.mp called
      subst site
      obtain ⟨g,found,signature⟩ := binding c.found
      exact ⟨g,c.preserved a.ready found,signature⟩
  · intro j used
    obtain ⟨f,member,nested⟩ := List.mem_flatMap.mp used
    rw [extended,List.mem_append,List.mem_singleton] at member
    rcases member with old | rfl
    · rw [(h.bodies _ old).facts.2.2] at nested
      contradiction
    · exact (List.not_mem_nil nested).elim
  · intro f member
    rw [extended,List.mem_append,List.mem_singleton] at member
    rcases member with old | rfl
    · exact CFunc.linkedIn_of_no_calls (h.bodies _ old).facts.2.1
    · exact c.preserved a.ready c.found

def Entry.result (a : c.Entry) (i : body.inputs) : Int :=
  cast (congrArg ScalarDecl.Value a.signed) (body.value i)

end PreparedCall
end ClosedExpressions

end CProgram


end LeanC
