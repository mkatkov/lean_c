import LeanC.Printer
import LeanC.Program
import LeanC.C99

/-!
# Single-file prototype emitter

`emitProgram` requires the source definitions in `ProgramMeetsSpec`. It emits
a stdio include, a pool-size comment, void functions with expression bodies,
and a main wrapper. `Tests/TestEmit.lean` compiles and runs the arithmetic
example. General C typing and semantic preservation are roadmap milestones.
-/

namespace LeanC

/-- This prototype prints parameterless functions and discards their values.
It cannot supply arguments or link external implementations. -/
private def emitFuncDef (slot : Nat) (f : CFunc) (proof : f.Executable)
    (_closed : f.parameters = []) : String :=
  "void " ++ emitFunctionId slot ++ "(void) {\n  " ++ f.bodySrc proof ++ "\n}\n"

/-- Emit only the definitions in the proved registry. Preservation through
the C text printer is still a separate obligation. -/
def emitProgram (p : CProgram) (proof : ProgramMeetsSpec p)
    (closed : ∀ f ∈ programFuncs p, f.parameters = []) : String :=
  let header := "#include <stdint.h>\n#include <stdio.h>\n"
  let poolComment := "// pool cells: " ++ toString (programPoolCells p) ++ "\n"
  let funcs := String.intercalate "\n" ((programFuncs p).attach.zipIdx.map fun (f,i) =>
    emitFuncDef i f.val (proof.defined f.val f.property) (closed f.val f.property))
  let mainFn := "int main(void) {\n  " ++ emitFunctionId p.main ++ "();\n  return 0;\n}\n"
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
