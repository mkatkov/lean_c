import LeanC.Printer.Closed
import Tests.TestProgram

/-! Run this file with Lean's --run to write the checked example bytes
to standard output. The generated file is experimental. -/
namespace TestPrinterBytes
open LeanC LeanC.Native LeanC.Printer TestProgram
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight

theorem closed : demoProg.ClosedExpressions (.signed demoReady) :=
  demoProg.prepareExpressions (.signed demoReady)

def sum := expr.Ebinop .Oadd (integerLiteral .s32 1) (integerLiteral .s32 2) (intType .s32)

theorem supported : Printable closed.deliver.val :=
  ⟨sum,3,rfl,.add (.literal (z := 1) (by decide)) (.literal (z := 2) (by decide)) (by decide)⟩

def demo : Printer.File closed := ⟨closed.deliver,supported⟩

theorem exact_bytes : demo.bytes = "int main(void) {\n  return ((1) + (2));\n}\n".toUTF8 := by
  rfl

/-- An inconsistent work limit rules out delivery before printing. -/
theorem rejected :
    ¬ ∃ h : ({demoProg with requiresCost := fun t _ => t.val 0 = 0} : CProgram).ClosedExpressions
      (.signed demoReady), Nonempty (Printer.File h) := by
  rintro ⟨_,⟨f⟩⟩
  exact no_zero_work_output f.delivered.property.source

/-- The actual bytes recover the expected result, but exceed the
original two-transition promise. -/
theorem gap :
    ∃ code, (∀ names, readC names demo.bytes = some code) ∧
      (∃ s, initial_state code s) ∧
      ∀ xi, ¬ Runs code (CExpr.constantLimits []) 3 xi 2 ∧
        Runs code (CExpr.constantLimits []) 3 xi 4 := by
  obtain ⟨_,code,read,start,both⟩ := demo.execution
  refine ⟨code,read,start,fun xi => ⟨fun bad => ?_,(both () xi 4).2.mpr (by decide)⟩⟩
  exact (by decide : ¬ 4 ≤ 2) ((both () xi 2).2.mp bad)

/-- Changing the file to return zero breaks the result for every cap. -/
theorem changed_return :
    ∃ code, (∀ names, readC names "int main(void) {\n  return (0);\n}\n".toUTF8 = some code) ∧
      ∀ xi cap, ¬ Runs code (CExpr.constantLimits []) 3 xi cap := by
  have parsed : readTyped "int main(void) {\n  return (0);\n}\n".toUTF8 =
      some (typedEntry (typedLiteral 0)) := read_literal (z := 0) (by decide)
  obtain ⟨b,tr,⟨s,start⟩,runs⟩ := (Rendered.literal (z := 0) (by decide)).program
  refine ⟨recoveredEntry b,fun names => ?_,?_⟩
  · unfold readC
    rw [parsed]
    simp [tr names]
  intro xi cap wrong
  obtain ⟨_,_,path,done,_⟩ :=
    ((runs (CExpr.constantLimits []) xi 4).mpr (by decide) s start).execution
  obtain ⟨_,_,_,_,other,_⟩ :=
    (wrong s start).all_returns (fun _ _ post => ⟨_,post.1⟩) path done
  have eq : word 0 = word 3 := by cases done; cases other
  exact (by decide : word 0 ≠ word 3) eq

/-- Exercise both the minimum spelling and nested parentheses through
an admitted delivery, including the positive sum as a subtree. -/
def edgeBody : CExpr DraftCtx CInt32Type :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CInt32Type) (.intLit .I32 true (-2147483648) rfl) rfl) demoBody

theorem edgeReady : edgeBody.DefinedI32 (CExpr.constantLimits []).forReturn
    (fun _ : Unit => I32Bindings.empty) (fun _ => -2147483645) :=
  edgeBody.constructI32 (CExpr.constantLimits []).forReturn fun _ =>
    .add (.literal (v := -2147483648) rfl)
      (.add (.literal (v := 1) rfl) (.literal (v := 2) rfl) rfl) rfl

def edgeProg : CProgram :=
  {demoProg with mods := [{ funcs := [mkFuncWithBody
    (CFunctionType.mk : CFunctionType .nil false CInt32Type) (.signed edgeReady)], pool := [] }]}

theorem edgeClosed : edgeProg.ClosedExpressions (.signed edgeReady) :=
  edgeProg.prepareExpressions (.signed edgeReady)

def edge : Printer.File edgeClosed :=
  ⟨edgeClosed.deliver,_,_,rfl,.add (.literal (z := -2147483648) (by decide))
    (.add (.literal (z := 1) (by decide)) (.literal (z := 2) (by decide)) (by decide))
    (by decide)⟩

theorem edge_bytes : edge.bytes =
    "int main(void) {\n  return ((-2147483647 - 1) + ((1) + (2)));\n}\n".toUTF8 := rfl

example : Printable (entry (.Ecast (.Ebinop .Oadd (integerLiteral .s32 (-2147483648))
    (integerLiteral .s32 1) (intType .s32)) (intType .s32))) :=
  ⟨_,_,rfl,.cast (.add (.literal (z := -2147483648) (by decide))
    (.literal (z := 1) (by decide)) (by decide))⟩

#guard (readTyped "int main(void) {\n  return (int)((-2147483647 - 1) + (1));\n}\n".toUTF8).isSome
#guard (readTyped "int main(void) {\n  return (2147483648);\n}\n".toUTF8).isNone
#guard (readTyped (demo.bytes ++ "extra".toUTF8)).isNone

end TestPrinterBytes

def main : IO Unit := do
  (← IO.getStdout).write TestPrinterBytes.demo.bytes
