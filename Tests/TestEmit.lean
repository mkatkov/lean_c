import LeanC.Emit
import Examples.ScopedAllocation
import Tests.TestAllocation
import Tests.TestLiteralsExpr
import LeanC.Context
import LeanC.Literals
import LeanC.Variables
import LeanC.Ops
import LeanC.Expr
import LeanC.Func
import LeanC.Program

open Lean IO

/-!
# Thin emission slice test (P1-B)

Machinery validation, not coverage: one certified demo program
(`add2`-shaped, pure `binop`, no calls) emits a single compilable `.c`
file FROM its `ProgramMeetsSpec` proof (`emitProgram` demands the proof,
D11), the test compiles it with the system C compiler (`cc`, fallback
`gcc`) and runs the binary, checking exit `0`. Every pain point → F13+.
-/

namespace TestEmit

open LeanC

section
open Examples.ScopedAllocation LeanC.C99

-- Translation validation covers trailing text, even unreachable declarations,
-- and observable behavior on paths where malloc succeeds.
example : decode (renderMain body ++ "extra") = none := rfl
example : decode (renderMain (body ++ [.mallocBytes argcExpr])) = none := rfl
example : ¬ Meets spec (renderMain [.mallocBytes argcExpr, .loadFirst, .returnAnswer]) := by
  intro h
  have observed := h.observes (n := 1) (by decide) (fun _ _ => true)
  change none = some _ at observed
  contradiction
end

/-- Demo body: `1 + 2` (signed I32), same shape as `TestCostSpec.add2`. -/
def demoBody : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 1 rfl) rfl)
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 2 rfl) rfl)

/-- The expression proof fixes the value and both bounds before printing. -/
theorem demoReady : demoBody.DefinedI32
    (((ScopedDraft.empty []).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1))
    (fun _ : Unit => I32Bindings.empty) (fun _ => 3) :=
  demoBody.constructConstantI32 fun _ =>
    .add (.literal (v := 1) rfl) (.literal (v := 2) rfl) rfl

def demoFunc : CFunc :=
  mkFuncWithBody (CFunctionType.mk : CFunctionType .nil false CInt32Type) (.signed demoReady)

def demoProg : CProgram :=
  { mods := [{ funcs := [demoFunc], pool := [] }],
    main := 0, pool := [], requiresCost := fun t m =>
      SourceRequirement.time TimeComplexity_O1 t m ∧
      SourceRequirement.memory MemoryComplexity_O1 t m }

example : programCallsComputed demoProg = [] := by
  simp [programCallsComputed, programFuncs, demoProg, demoFunc,
    demoBody, mkFuncWithBody, exprCalls, CFunc.calls]

example : programNestedComputed demoProg = [] := by
  simp [programNestedComputed, programFuncs, demoProg, demoFunc,
    demoBody, mkFuncWithBody, exprNested, CFunc.nested]

/-- Certified demo program (the proof the emitter trusts). -/
theorem demoProof : ProgramMeetsSpec demoProg :=
  mkProgramMeetsSpec demoProg
    ⟨demoFunc, rfl⟩
    (by intro f hf
        simp only [programFuncs, demoProg] at hf
        cases hf with
        | head _ => exact .defined
        | tail _ h => cases h)
    (by intro s hs
        have hempty : programCallsComputed demoProg = [] := by
          simp [programCallsComputed, programFuncs, demoProg, demoFunc,
            demoBody, mkFuncWithBody, exprCalls, CFunc.calls]
        rw [hempty] at hs
        cases hs)
    (by intro slot hf
        have hempty : programNestedComputed demoProg = [] := by
          simp [programNestedComputed, programFuncs, demoProg, demoFunc,
            demoBody, mkFuncWithBody, exprNested, CFunc.nested]
        rw [hempty] at hf
        cases hf)

/-- Requiring zero work for this addition rules out the very argument
needed to call emitProgram, even if every other check succeeds. -/
theorem no_zero_work_output :
    ¬ ProgramMeetsSpec { demoProg with requiresCost := fun t _ => t.val 0 = 0 } := by
  intro h
  have impossible : 2 = 0 := h.cost
  contradiction

/-- Emitted source (from the proof, D11). -/
def demoC : String := emitProgram demoProg demoProof (by
  intro f hf
  change f ∈ [demoFunc] at hf
  obtain rfl := List.mem_singleton.mp hf
  rfl)

/-- Evaluate the emitted expressions in C and observe their values. -/
private def expressionChecks : String :=
  let minusOne := TestAllocation.literal (-1) rfl
  let minusTwo := TestAllocation.literal (-2) rfl
  let negate : CExpr DraftCtx CInt32Type := .unop CNegOp.neg minusOne
  let quotient : CExpr DraftCtx CInt32Type := .binop CDivOp.div (TestAllocation.literal 7 rfl) minusTwo
  let remainder : CExpr DraftCtx CInt32Type := .binop CModOp.mod (TestAllocation.literal 7 rfl) minusTwo
  let widen := TestLiteralsExpr.i16FromI8
  let checks := [(emitExpr widen, "1"), (emitExpr (.cast widen .widen16_32), "1"),
    (emitExpr (.cast minusOne .widen32_64), "-1"), (emitExpr (.cast minusOne .toUnsigned32), "UINT32_MAX"),
    (emitExpr (.cast minusOne .toFloat32), "-1.0f"), (emitExpr negate, "1"),
    (emitExpr quotient, "-3"), (emitExpr remainder, "1"), (emitExpr TestLiteralsExpr.agetExpr, "30"),
    (emitExpr TestAllocation.selector, "1"), (emitExpr TestAllocation.count, "4")]
  "#include <stdint.h>\nint main(void) {\n" ++
    String.join (checks.map fun (expr, expected) => s!"  if (({expr}) != {expected}) return 1;\n") ++
    "  return 0;\n}\n"

/-- Try `cc`, fallback `gcc` (probe at runtime, fail loudly if absent). -/
def compileC (cPath binPath : String) : IO Bool := do
  let args := #["-std=c99", "-pedantic-errors", "-o", binPath, cPath]
  let ccOut ← try
    IO.Process.output { cmd := "cc", args := args }
  catch _ =>
    pure { exitCode := (1 : UInt32), stdout := "", stderr := "cc missing" }
  if ccOut.exitCode == 0 then
    pure true
  else do
    IO.println s!"cc failed ({ccOut.exitCode}): {ccOut.stderr}; trying gcc"
    let gccOut ← try
      IO.Process.output { cmd := "gcc", args := args }
    catch e =>
      throw (.userError s!"no C compiler (cc and gcc absent): {e}")
    if gccOut.exitCode == 0 then
      pure true
    else do
      IO.eprintln s!"FAIL: C compile failed: {gccOut.stderr}"
      pure false

private def compileAndRun (dir : System.FilePath) (name source : String) : IO UInt32 := do
  let cPath := (dir / (name ++ ".c")).toString
  let binPath := (dir / name).toString
  IO.FS.writeFile cPath source
  let compiled ← compileC cPath binPath
  if !compiled then
    return 1
  let runOut ← try
    IO.Process.output { cmd := binPath, args := #[] }
  catch e =>
    IO.eprintln s!"FAIL: running {binPath}: {e}"
    pure { exitCode := (1 : UInt32), stdout := "", stderr := toString e }
  if runOut.exitCode == 0 then
    IO.println s!"OK: {binPath} exited 0" *> pure 0
  else
    IO.eprintln s!"FAIL: {binPath} exited {runOut.exitCode}: {runOut.stderr}" *> pure 1

def test : IO UInt32 :=
  IO.FS.withTempDir fun dir => do
    let result ← compileAndRun dir "demo" demoC
    if result != 0 then return result
    compileAndRun dir "expressions" expressionChecks

end TestEmit
