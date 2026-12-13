import LeanC.CostSpec
import LeanC.Loop
import LeanC.Context
import LeanC.Literals
import LeanC.Variables
import LeanC.Ops
import LeanC.Expr
import LeanC.Func
import LeanC.Program
import Examples.ComplexityLinear

open Lean IO

/-!
# Tests for unified cost specs (CostSpec + syntax measurement + budget)

Compile-time `example`s lock the unification (exact + `O1` in one
value, statements preserve `O1`); the `IO` runner replays the closed
bounds budgets actually check (`add2` time `1` / mem `0`, `"hello"`
mem `6`, tiny-device accept/reject).
-/

namespace TestCostSpec

open LeanC

/-- `1 + 2` over signed I32 (same shape as the stdlib pilot). -/
def add2 : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 1 rfl) rfl)
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 2 rfl) rfl)

/-- `"hello"` literal (6 bytes including the terminator). -/
def hello : CLiteral (CGlobalStaticMemoryBlock (CCharType Unit) 6) :=
  CLiteral.strLit "hello" rfl

/-- ATtiny-class envelope: 2KB SRAM, 100k cycles, 512 stack, 32KB flash. -/
def attiny : DeviceSpec :=
  { flash := 32768, sram := 2048, stack := 512, maxCycles := 100000 }

/-- Zero-cycle device: rejects anything non-empty (negative control). -/
def noCycles : DeviceSpec :=
  { flash := 32768, sram := 2048, stack := 512, maxCycles := 0 }

/-! ## Compile-time: exact + asymptotic in one value -/

example : costInClass (axis := .time) StepCost TimeComplexity_O1
    (litTimeCost (.intLit .I32 true 42 rfl)) :=
  litTime_in_o1 _

example : costInClass (axis := .memory) CellCost MemoryComplexity_O1
    (litMemCost hello) :=
  litMem_in_o1 _

example : costInClass (axis := .time) StepCost TimeComplexity_O1
    (exprTimeCost add2) :=
  exprTime_in_o1 _ ⟨trivial, trivial⟩

example : costInClass (axis := .memory) CellCost MemoryComplexity_O1
    (exprMemCost add2) :=
  exprMem_in_o1 _ ⟨trivial, trivial⟩

example : costInClass (axis := .time) StepCost TimeComplexity_O1
      (assignTime (exprTimeCost add2)) ∧
    costInClass (axis := .memory) CellCost MemoryComplexity_O1
      (assignMem (exprMemCost add2)) :=
  assignExpr_in_o1 _ ⟨trivial, trivial⟩ ⟨trivial, trivial⟩

/-- Parametric bounds behind the `O1` claims (what budgets evaluate at
`n`; N1 `Nat → Nat`). -/
example (n : Nat) : exprTimeBound add2 n = 1 := rfl
example (n : Nat) : exprMemBound add2 n = 0 := rfl
example : litMemBound hello = 6 := rfl
example : litTimeBound hello = 1 := rfl

/-- Budget soundness: accept gives all four inequalities (Fix 2:
`flashCells`/`stackCells` explicit — `add2` uses `0`/`0`). -/
example : fitsExprAt attiny add2 0 0 0 = true := rfl
example : fitsExprAt noCycles add2 0 0 0 = false := rfl

example (h : fitsExprAt attiny add2 0 0 0 = true) :
    exprTimeFn add2 0 ≤ attiny.maxCycles ∧ exprMemFn add2 0 ≤ attiny.sram ∧
      (0 : Nat) ≤ attiny.flash ∧ (0 : Nat) ≤ attiny.stack :=
  fitsExprAt_true h

/-! ## Typed context positions and argument charges -/

abbrev Block := CGlobalStaticMemoryBlock (CCharType Unit) 3
abbrev First := CFunctionType (CVarScope.cons Block .nil) false CInt32Type
abbrev Next := CFunctionType (CVarScope.cons CInt32Type .nil) false CInt32Type
abbrev Nullary := CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type
abbrev Scope := ScopedDraft [First, Next]
def first : CVarRef Scope First := ⟨0,rfl⟩
def nextRef : CVarRef Scope Next := ⟨1,rfl⟩

def external : CFunc.{1} :=
  mkLeafFunc (CFunctionType.mk : First) (fun _ => 10) (fun _ => 0)

def typedCall : CExpr Scope CInt32Type :=
  external.invoke first rfl fun
    | ⟨0,_⟩ => (.lit (.strLit "hi" rfl) rfl : CExpr Scope Block)

example (n : Nat) : exprTimeBound typedCall n = 1 + 10 + 1 := rfl
example (n : Nat) : exprMemBound typedCall n = stringExtent "hi" := rfl

example : costInClass (axis := .time) StepCost TimeComplexity_O1 (exprTimeCost typedCall) :=
  exprTime_in_o1 _ ⟨by rintro ⟨i,h⟩; match i with
                      | 0 => exact True.intro
                      | _+1 => simp at h,
    BigO.const_le_one _ (K := 10) (fun _ => Nat.le_refl _)⟩

example : costInClass (axis := .memory) CellCost MemoryComplexity_O1 (exprMemCost typedCall) :=
  exprMem_in_o1 _ ⟨by rintro ⟨i,h⟩; match i with
                     | 0 => exact True.intro
                     | _+1 => simp at h,
    BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)⟩

def noArgs := (CFunctionType.mk : Nullary)
def leaf : CFunc.{1} := mkLeafFunc noArgs (fun _ => 10) (fun _ => 0)
def callerBody : CExpr (ScopedDraft [Nullary]) CInt32Type :=
  leaf.invoke (⟨0,rfl⟩ : CVarRef _ Nullary) rfl (fun i => Fin.elim0 i)

def caller : CFunc :=
  measureFunc noArgs callerBody (fun _ => 11) (fun _ => 0)
    ⟨fun _ => Nat.le_refl _, fun _ => Nat.le_refl _⟩

def prog : CProgram :=
  { mods := [{ funcs := [leaf, caller], pool := [] }], main := 1, pool := [] }

theorem resolved : callResolves prog 0 Nullary (fun _ => 10) (fun _ => 0) :=
  ⟨leaf,rfl,rfl,rfl,rfl⟩

example : resolved.ref.toNat = 0 := rfl
example : programCallsComputed prog = [⟨0,Nullary,fun _ => 10,fun _ => 0⟩] := rfl
example : programNestedComputed prog = [] := rfl
example : programWorstTime prog 0 = 11 := rfl
example : programPoolCells prog = 0 := rfl
example : programFitsDevice prog attiny 0 0 = true := rfl

theorem callsResolve : ProgramCallsResolve prog := by
  intro site member
  change site ∈ [⟨0,Nullary,fun _ => 10,fun _ => 0⟩] at member
  obtain rfl := List.mem_singleton.mp member
  exact resolved

/-- Binding is usable on the measured registry before any body can be emitted. -/
example : ∃ f, programFindFunc prog 0 = some f ∧
    funcMatchesCall f Nullary (fun _ => 10) (fun _ => 0) ∧
    ∀ g, programFindFunc prog 0 = some g → g = f :=
  callsResolve.call_binding (caller := caller) (site := ⟨0, Nullary, fun _ => 10, fun _ => 0⟩)
    (List.mem_cons_of_mem _ (List.mem_singleton.mpr rfl)) (List.mem_singleton.mpr rfl)

example : ProgramNestedResolve prog := by
  intro _ h
  change _ ∈ ([] : List Nat) at h
  cases h

/-- The calls resolve and fit their bounds. The external implementation
and the measured caller still cannot supply an executable program. -/
example : ¬ ProgramMeetsSpec prog :=
  measured_no_program (slot := 1) (show programFindFunc prog 1 = some caller from rfl)

/-- Even with equal costs, a conflicting type cannot resolve at this slot. -/
example {α : Type} (different : leaf.signature ≠ α) :
    ¬ callResolves prog 0 α (fun _ => 10) (fun _ => 0) :=
  fun h => different (h.signature_eq (f := leaf) rfl)

example : ¬ callResolves prog 0 Nullary (fun _ => 1) (fun _ => 0) := by
  rintro ⟨f,lookup,_,cost,_⟩
  obtain rfl := programFindFunc_unique lookup (show programFindFunc prog 0 = some leaf from rfl)
  exact (by decide : (10 : Nat) ≠ 1) (congrFun cost 0)

/-! ## Fix 2: pool + width + full budget -/

example : poolCells [] = 0 := rfl
example : tableMemCells 1 4 = 4 := rfl
example : tableMemCells 4 4 = 16 := rfl

/-- `hello` pool (6 bytes including the terminator) fits `attiny.flash`, rejects tiny flash. -/
def tinyFlash : DeviceSpec :=
  { flash := 4, sram := 2048, stack := 512, maxCycles := 100000 }

example : poolCells [{ ty := CGlobalStaticMemoryBlock (CCharType Unit) 6, cells := 6 }] = 6 := rfl
example : fitsBudget attiny 1 0 6 0 = true := rfl
example : fitsBudget tinyFlash 1 0 6 0 = false := rfl

example (h : fitsBudget attiny 1 0 6 0 = true) :
    (1 : Nat) ≤ attiny.maxCycles ∧ (0 : Nat) ≤ attiny.sram ∧
      (6 : Nat) ≤ attiny.flash ∧ (0 : Nat) ≤ attiny.stack :=
  fitsBudget_true h

/-! ## N1: parametric call varies with `n` (fails before N1) -/

/-- Linear callee spec (`fun n => n`, not `O1`): caller threads `n`. -/
def linearCall : CExpr (ScopedDraft [Nullary]) CInt32Type :=
  (mkLeafFunc.{0} noArgs (fun n => n) (fun _ => 0)).invoke (⟨0,rfl⟩ : CVarRef _ Nullary) rfl (fun i => Fin.elim0 i)

example : exprTimeFn linearCall 5 = 0 + 5 + 1 := rfl
example : exprTimeFn linearCall 10 = 0 + 10 + 1 := rfl
example : exprTimeFn linearCall 5 ≠ exprTimeFn linearCall 10 := by decide

/-- Typed nesting preserves the inner memory peak and both call sites. -/
def nestedCall : CExpr Scope CInt32Type :=
  (mkLeafFunc.{0} (CFunctionType.mk : Next) (fun _ => 2) (fun _ => 1)).invoke nextRef rfl fun
    | ⟨0,_⟩ => typedCall

example (n : Nat) : exprMemBound nestedCall n = stringExtent "hi" := rfl
example (n : Nat) : exprTimeBound nestedCall n = 15 := rfl
example : (exprCalls nestedCall).map CallSite.slot = [1,0] := rfl
example : exprNested nestedCall = [0] := rfl
example (v : CVarRef DraftCtx Nullary) : False := v.no_empty

/-- A locally declared slot can still be missing from the program.
The program traversal detects it in the stored body. -/
def bogusBody : CExpr (ScopedDraft [Nullary, Nullary, Nullary]) CInt32Type :=
  leaf.invoke (⟨2,rfl⟩ : CVarRef _ Nullary) rfl (fun i => Fin.elim0 i)

def bogusCaller : CFunc :=
  measureFunc noArgs bogusBody (fun _ => 11) (fun _ => 0)
    ⟨fun _ => Nat.le_refl _, fun _ => Nat.le_refl _⟩

def progBogus : CProgram :=
  { mods := [{ funcs := [leaf, bogusCaller], pool := [] }], main := 1, pool := [] }

example : programCallsComputed progBogus = [⟨2,Nullary,fun _ => 10,fun _ => 0⟩] := rfl

theorem missingSlot : ¬ ProgramCallsResolve progBogus := by
  intro h
  obtain ⟨_,invalid,_⟩ := h ⟨2,Nullary,fun _ => 10,fun _ => 0⟩ (.head _)
  change none = some _ at invalid
  contradiction

example : ¬ ProgramMeetsSpec progBogus := fun h => missingSlot h.callsResolve

/-- N2 measured body: `add2` func built via `measureFunc` (not free `Nat`s). -/
def add2Measured : CFunc :=
  measureFunc noArgs add2 (fun _ => 1) (fun _ => 0)
    ⟨fun _ => Nat.le_refl _, fun _ => Nat.le_refl _⟩

example : add2Measured.bodyTime = exprTimeBound add2 := rfl
example : add2Measured.bodyMem = exprMemBound add2 := rfl

/-! ## N4: bounded loop — first `linear` inhabitant + `0`-iter `O1` -/

/-- `0` iters is `Zero`-exact/`O1` (N4 `O1` case). -/
example : costInZero StepCost (forNTime 0 (constStepBody 1)) :=
  forNTime_zero_in_zero _
example : costInClass (axis := .time) StepCost TimeComplexity_O1
    (forNTime 0 (constStepBody 1)) :=
  forNTime_zero_in_o1 _

/-- Core linear inhabitant: `n` iters of uniform-`O1` body is `poly 1`. -/
example : costInClass (axis := .time) StepCost (TimeComplexity_poly 1)
    (forNDiagTime (constStepBody 1)) :=
  forNDiag_const_linear 1

/-- `linear` (`Examples`) inhabitant via same uniform bound (`glinear`). -/
theorem forNDiag_linear_glinear :
    costInClass (axis := .time) StepCost TimeComplexity_linear
      (forNDiagTime (constStepBody 1)) := by
  show BigO (HasCost.cost (forNDiagTime (constStepBody 1))) glinear
  refine ⟨1, 0, fun n _ => ?_⟩
  show forNTimeAux n (constStepBody 1) n ≤ 1 * Nat.max (glinear n) 1
  have hsum : forNTimeAux n (constStepBody 1) n ≤ n * 1 :=
    forNTimeAux_le (constStepBody_uniform 1) n n
  have h1 : n * 1 = n := Nat.mul_one n
  rw [h1] at hsum
  show forNTimeAux n (constStepBody 1) n ≤ 1 * Nat.max (glinear n) 1
  simp only [glinear, Nat.one_mul]
  exact Nat.le_trans hsum (Nat.le_max_left _ _)

example : costInClass (axis := .time) StepCost TimeComplexity_linear
    (forNDiagTime (constStepBody 1)) :=
  forNDiag_linear_glinear

/-- Diagonal mem stays `O1`. -/
example : costInClass (axis := .memory) CellCost MemoryComplexity_O1
    (forNDiagMem countdownMemBody) :=
  forNDiagMem_in_o1 countdownMem_uniform

/-! ## N5: unbounded marker compiles, cites `no_divergent_cost` -/

example (c : Nat → Nat) : ¬ IsDivergentCost c := whileTrue_no_divergent c
example : ComplexityLE TimeComplexity_UNBOUND TimeComplexity_UNDECIDABLE :=
  complexityLE_unbound_undecidable

def assertEq (expected actual : String) : IO Bool :=
  if expected == actual then
    IO.println s!"OK: {actual}" *> pure true
  else
    IO.eprintln s!"FAIL: expected {expected} but got {actual}" *> pure false

def test : IO UInt32 := do
  let mut ok := true
  -- parametric exact bounds at input size 0 (not asymptotics; N1 `Nat → Nat`)
  ok := (← assertEq "1" (toString (exprTimeBound add2 0))) && ok
  ok := (← assertEq "0" (toString (exprMemBound add2 0))) && ok
  ok := (← assertEq "6" (toString (litMemBound hello))) && ok
  ok := (← assertEq "1" (toString (litTimeBound hello))) && ok
  -- tiny-device accept / reject at input size 0 (Fix 2: flash/stack explicit)
  ok := (← assertEq "true" (toString (fitsExprAt attiny add2 0 0 0))) && ok
  ok := (← assertEq "false" (toString (fitsExprAt noCycles add2 0 0 0))) && ok
  ok := (← assertEq "true" (toString (fitsBudget attiny 1 0 0 0))) && ok
  ok := (← assertEq "false" (toString (fitsBudget noCycles 1 0 0 0))) && ok
  -- N1 checked call bounds at 0 (1 + 10 + 1 = 12 time, max 3 0 = 3 mem)
  ok := (← assertEq "12" (toString (exprTimeBound typedCall 0))) && ok
  ok := (← assertEq "3" (toString (exprMemBound typedCall 0))) && ok
  ok := (← assertEq "11" (toString (programWorstTime prog 0))) && ok
  ok := (← assertEq "true" (toString (programFitsDevice prog attiny 0 0))) && ok
  -- Fix 2: pool + width + full budget
  ok := (← assertEq "6" (toString (poolCells [{ ty := CGlobalStaticMemoryBlock (CCharType Unit) 6, cells := 6 }]))) && ok
  ok := (← assertEq "16" (toString (tableMemCells 4 4))) && ok
  ok := (← assertEq "true" (toString (fitsBudget attiny 1 0 6 0))) && ok
  ok := (← assertEq "false" (toString (fitsBudget tinyFlash 1 0 6 0))) && ok
  -- N1: parametric call varies with n (6 vs 11)
  ok := (← assertEq "6" (toString (exprTimeFn linearCall 5))) && ok
  ok := (← assertEq "11" (toString (exprTimeFn linearCall 10))) && ok
  -- N3: nested-call mem = max (3), not 0
  ok := (← assertEq "3" (toString (exprMemBound typedCall 1))) && ok
  ok := (← assertEq "3" (toString (exprMemBound nestedCall 0))) && ok
  -- N4: bounded loop computes (0 iters → 0; n=5 iters of K=1 → 5)
  ok := (← assertEq "0" (toString ((forNTime 0 (constStepBody 1)).val 7))) && ok
  ok := (← assertEq "5" (toString ((forNDiagTime (constStepBody 1)).val 5))) && ok
  -- unified specs compiled (examples above); runtime confirms numbers
  IO.println "OK: CostSpec exact+O1 (lit/expr/assign), closed bounds, tiny budget accept/reject"
  IO.println "OK: N1 parametric call (varies with n; leaf fun _ => K) + N3 nested-mem max"
  IO.println "OK: N2 program cert (bogus rejected, measured body) + N4 linear (poly1/linear) + N5 marker"
  IO.println "OK: Typed calls, positional resolution and program bounds"
  IO.println "OK: Fix2 pool/width/full-budget (all four limits checked)"
  if ok then
    IO.println "All costspec tests passed." *> pure 0
  else
    pure 1

end TestCostSpec