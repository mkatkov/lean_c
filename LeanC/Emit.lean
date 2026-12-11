import LeanC.Program
import LeanC.C99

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

namespace C99

/-- The immutable startup parameters are x0 (argc) and x1 (argv).
The statement fragment introduces p and answer in its local state. -/
abbrev MainScope := ScopedDraft [CInt32Type, CPointerType (CPointerType (CCharType Unit))]
abbrev MainStmt := Statement (CExpr MainScope CInt32Type)

private def emitMainStmt : MainStmt → String
  | .ignoreArgv => "  (void)x1;"
  | .ifNonpositiveReturn e code => s!"  if ({emitExpr e} <= 0) return {code};"
  | .mallocBytes e => s!"  unsigned char *p = malloc((size_t)({emitExpr e}));"
  | .ifNullReturn code => s!"  if (p == NULL) return {code};"
  | .storeFirst e => s!"  p[0] = (unsigned char)({emitExpr e});"
  | .loadFirst => "  int answer = p[0];"
  | .release => "  free(p);"
  | .returnAnswer => "  return answer;"

def renderMain (body : List MainStmt) : String :=
  String.intercalate "\n" (["#include <limits.h>", "#include <stdint.h>", "#include <stdlib.h>",
    "#if CHAR_BIT != 8 || INT_MAX != 2147483647 || INT_MIN != (-2147483647-1) || SIZE_MAX < INT_MAX",
    "#error unsupported target", "#endif", "int main(int x0, char **x1) {"] ++
    body.map emitMainStmt ++ ["}", ""])

/-- Emit the exact text validated against the intended outcomes. -/
def emitCertifiedMain (body : List MainStmt) (spec : Nat → CAllocatorReply → Observation)
    (correct : Meets spec (renderMain body)) : { source : String // Meets spec source } :=
  ⟨renderMain body, correct⟩

end C99

end LeanC
