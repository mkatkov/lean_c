import LeanC.Context
import LeanC.Func
import LeanC.Modules
import LeanC.Construction
import LeanC.CallUsage

/-!
# Program data and modeled obligations

`ProgramMeetsSpec p` certifies the entry name, modeled body bounds, resolution
of represented call sites by name and cost, and the requested bounds
on the declared costs of the registered functions.
Traversal follows every typed argument in `CExpr.invoke`. Legacy
`CExpr.call` nodes expose only the outer call and opaque argument strings.
`emitProgram` requires the certificate. `programFitsDevice` separately
compares numeric budgets using the program and a supplied stack size.
-/

namespace LeanC

/-- WHAT a program is: modules + designated `main` + pool (P1-A3: NO
stored site list — call-site lists are computed `flatMap` defs below,
D9. P2 E4: vacuous True soundness field deleted). -/
structure CProgram where
  (mods : List CModule.{u})
  (main : String)
  (pool : List LiteralPoolEntry)
  (requiresCost : SourceRequirement := fun _ _ => True)

/-- All funcs in all modules (flat registry for call resolution). -/
def programFuncs (p : CProgram) : List CFunc :=
  p.mods.flatMap (fun m => m.funcs)

/-- Lookup by name across modules. -/
def programFindFunc (p : CProgram) (fname : String) : Option CFunc :=
  (programFuncs p).find? (fun f => f.fname == fname)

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

/-- A `call` site resolves: some registered func has this name AND the
stored `declaredTime/Mem` functions equal its spec (N1 parametric
equality, `rfl` for same `fun _ => K` literal). This is what discharges
the `CExpr.call` local-cost assumption (Fix 1 + N1). -/
def callResolves (p : CProgram) (fname : String)
    (dt dm : Nat → Nat) : Prop :=
  ∃ f ∈ programFuncs p, f.fname = fname ∧ f.declaredTime = dt ∧ f.declaredMem = dm

/-- Collect the explicit call nodes in every stored function body. This
also visits a callee's body when it appears elsewhere in the registry. -/
def programCallsComputed (p : CProgram) : List CallSite :=
  (programFuncs p).flatMap (fun f => f.calls)

/-- P1-A3 nested obligations computed (D12 existence-only): `flatMap`
over stored `CFunc.nested` (`exprNested` traversal). -/
def programNestedComputed (p : CProgram) : List String :=
  (programFuncs p).flatMap (fun f => f.nested)

/-- P1-A3 program-wide call resolution over the COMPUTED list: every
traversed call site resolves. Unresolved call ⇒ no proof (existential
fails for bogus `fname` or mismatched spec fns). A body containing
`call "bogus" …` yields no `ProgramMeetsSpec` even if the producer
"forgets" — there is no list to forget from. -/
def ProgramCallsResolve (p : CProgram) : Prop :=
  ∀ s ∈ programCallsComputed p, callResolves p s.fname s.declaredTime s.declaredMem

/-- Require each name inside a typed argument to exist in the registry. -/
def ProgramNestedResolve (p : CProgram) : Prop :=
  ∀ fname ∈ programNestedComputed p, ∃ f ∈ programFuncs p, (f.fname == fname) = true

/-- THE program spec certificate: main resolves + every body fits its
declaration (pointwise `∀ n`) + every COMPUTED call site resolves (P1-A3)
+ every nested fname exists + (extensionally) the worst envelope covers
every func pointwise. Carrying `callResolves` per call site is via
`ProgramCallsResolve` over `programCallsComputed`; this bundles the
program-wide obligations. -/
structure ProgramMeetsSpec (p : CProgram) : Prop where
  cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩
  mainExists : ∃ f ∈ programFuncs p, f.fname = p.main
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

/-- Build the full certificate from its parts: worst-cover + bodies +
calls + nested + main. The `worstCovers` field is always
`programWorstCovers p`, so a program proof includes its cost requirement,
entry, bodies, call sites and nested calls. Unresolved call ⇒ no
`callsResolve` proof ⇒ no `ProgramMeetsSpec` (see bogus-in-body
negative test). -/
theorem mkProgramMeetsSpec (p : CProgram)
    (hmain : ∃ f ∈ programFuncs p, f.fname = p.main)
    (hbodies : ∀ f ∈ programFuncs p,
      (∀ n, f.bodyTime n ≤ f.declaredTime n) ∧ (∀ n, f.bodyMem n ≤ f.declaredMem n))
    (hcalls : ProgramCallsResolve p)
    (hnested : ProgramNestedResolve p)
    (cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩ := by exact sourceCosts) :
    ProgramMeetsSpec p :=
  { cost := cost, mainExists := hmain, allBodiesFit := hbodies, callsResolve := hcalls,
    nestedResolve := hnested, worstCovers := programWorstCovers p }

/-- Both source bounds cover every modeled evaluation of each registered
function. For external functions this is conditional on their contracts. -/
theorem ProgramMeetsSpec.usage {p : CProgram} (h : ProgramMeetsSpec p)
    {f : CFunc} (member : f ∈ programFuncs p) (n : Nat) :
    (f.usage n).Fits (programWorstTime p n) (programWorstMem p n) :=
  (f.declared_fits n).relax (h.worstCovers f member n).1 (h.worstCovers f member n).2

end LeanC
