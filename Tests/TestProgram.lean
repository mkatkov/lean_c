import LeanC.Program

/-! Source admission and resource bounds for a program returning 3. -/

namespace TestProgram
open LeanC

/-- Demo body: `1 + 2` (signed I32), same shape as `TestCostSpec.add2`. -/
def demoBody : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 1 rfl) rfl)
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 2 rfl) rfl)

/-- The expression proof fixes the value and both bounds before program construction. -/
theorem demoReady : demoBody.DefinedI32
    (CExpr.constantLimits []).forReturn
    (fun _ : Unit => I32Bindings.empty) (fun _ => 3) :=
  demoBody.constructI32 (CExpr.constantLimits []).forReturn fun _ =>
    .add (.literal (v := 1) rfl) (.literal (v := 2) rfl) rfl

def demoFunc : CFunc :=
  mkFuncWithBody (CFunctionType.mk : CFunctionType .nil false CInt32Type) (.signed demoReady)

example : demoFunc.Executable := .defined
example : demoFunc.bodyTime 0 = 1 ∧ demoFunc.declaredTime 0 = 2 ∧
    demoFunc.declaredMem 0 = 0 := ⟨rfl, rfl, rfl⟩

def demoProg : CProgram :=
  { mods := [{ funcs := [demoFunc], pool := [] }],
    main := 0, pool := [], requiresCost := fun t m =>
      SourceRequirement.time TimeComplexity_O1 t m ∧
      SourceRequirement.memory MemoryComplexity_O1 t m }

theorem noCalls : programCallsComputed demoProg = [] := by
  simp [programCallsComputed, programFuncs, demoProg, demoFunc,
    demoBody, mkFuncWithBody, exprCalls, CFunc.calls]

theorem noNested : programNestedComputed demoProg = [] := by
  simp [programNestedComputed, programFuncs, demoProg, demoFunc,
    demoBody, mkFuncWithBody, exprNested, CFunc.nested]

/-- The definition, entry, call obligations and source bounds hold together. -/
theorem demoProof : ProgramMeetsSpec demoProg :=
  mkProgramMeetsSpec demoProg
    ⟨demoFunc, rfl⟩
    (by intro f hf
        simp only [programFuncs, demoProg] at hf
        cases hf with
        | head _ => exact .defined
        | tail _ h => cases h)
    (by intro _ h; simp [noCalls] at h)
    (by intro _ h; simp [noNested] at h)

/-- The addition and return cannot fit a zero-work program budget. -/
theorem no_zero_work_output :
    ¬ ProgramMeetsSpec { demoProg with requiresCost := fun t _ => t.val 0 = 0 } := by
  intro h
  have impossible : 2 = 0 := h.cost
  contradiction

end TestProgram
