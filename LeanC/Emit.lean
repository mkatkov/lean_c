import LeanC.Program

/-!
# Single-file prototype emitter

`emitProgram` requires the modeled `ProgramMeetsSpec` certificate. It emits
a stdio include, a pool-size comment, void functions with expression bodies,
and a main wrapper. `Tests/TestEmit.lean` compiles and runs the arithmetic
example. General C typing and semantic preservation are roadmap milestones.
-/

namespace LeanC

/-- Multi-line func definition from the `CFunc` inductive (P2 E4:
matches by construction, no empty-string test — `leaf`
is external by construction, `withBody` emits from computed body).
External (`leaf`, e.g. `mkLeafFunc "puts"`) emits a comment,
not a conflicting redefinition. -/
def emitFuncDef (f : CFunc) : String :=
  match f with
  | .leaf fname _ _ => "// external: " ++ fname ++ "\n"
  | @CFunc.withBody _ _ _ _ fname body _ _ _ =>
    "void " ++ fname ++ "(void) {\n  " ++ emitExpr body ++ ";\n}\n"

/-- Emit the selected entry call and return zero from the main wrapper.
The caller supplies the program's modeled certificate. -/
def emitProgram (p : CProgram) (_ : ProgramMeetsSpec p) : String :=
  let header := "#include <stdint.h>\n#include <stdio.h>\n"
  let poolComment := "// pool cells: " ++ toString (programPoolCells p) ++ "\n"
  let funcs := String.intercalate "\n" ((programFuncs p).map emitFuncDef)
  let mainFn := "int main(void) {\n  " ++ p.main ++ "();\n  return 0;\n}\n"
  header ++ poolComment ++ funcs ++ "\n" ++ mainFn

end LeanC
