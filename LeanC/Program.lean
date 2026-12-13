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

/-- Every position carries a source definition. A registry used only for
cost analysis cannot become an executable program by resolving its calls. -/
structure ProgramMeetsSpec (p : CProgram) : Prop where
  defined : ∀ f ∈ programFuncs p, f.Executable
  cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩
  mainExists : ∃ f, programFindFunc p p.main = some f
  allBodiesFit : ∀ f ∈ programFuncs p,
    (∀ n, f.bodyTime n ≤ f.declaredTime n) ∧ (∀ n, f.bodyMem n ≤ f.declaredMem n)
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
    (cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩ := by exact sourceCosts) :
    ProgramMeetsSpec p :=
  { defined := definitions, cost := cost, mainExists := hmain,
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

end CProgram


end LeanC
