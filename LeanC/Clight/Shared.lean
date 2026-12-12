import Lean

namespace LeanC.Clight
open Lean Elab Term

/- Interpret the shared models' Rocq `Z.div` and `Z.modulo` with floor
division, including negative divisors. The source C operators use tdiv/tmod. -/
namespace Model
abbrev floorDiv := Int.fdiv
abbrev zmod := Int.fmod
end Model

/-- Exact model source compiled into this Lean library. -/
def modelSource := include_str "../../Clight/I32Model.v"

def integerModelSource := include_str "../../Clight/IntegerModel.v"

def floatModelSource := include_str "../../Clight/FloatModel.v"

def objectModelSource := include_str "../../Clight/ObjectModel.v"

/-- Read the complete body of a named Gallina definition in the model's common
functional syntax. Rocq and Lean elaborate the body against their native
integer, syntax-tree and option types. -/
private def sharedBody (model : String) (name : StrLit) (expected : Expr) : TermElabM Expr := do
  let candidates := ["Definition", "Fixpoint"].flatMap fun keyword =>
    (model.splitOn ("\n" ++ keyword ++ " " ++ name.getString ++ " ")).drop 1
  let [tail] := candidates | throwError "expected one model declaration named {name}"
  let decl :: _ :: _ := tail.splitOn ".\n" | throwError "unterminated declaration {name}"
  let [_, body] := decl.splitOn ":=" | throwError "expected one definition body for {name}"
  let source := body.trim
  -- Gallina closes a top-level pattern match with an explicit end.
  let source := if source.startsWith "match " && source.endsWith "end" then source.dropRight 3 else source
  match Parser.runParserCategory (← getEnv) `term source with
  | .ok stx => elabTerm stx expected
  | .error message => throwError "could not parse shared definition {name}: {message}"

elab "i32_shared% " name:str : term <= expected => sharedBody modelSource name expected
elab "integer_shared% " name:str : term <= expected => sharedBody integerModelSource name expected

elab "float_shared% " name:str : term <= expected => sharedBody floatModelSource name expected

elab "object_shared% " name:str : term <= expected => sharedBody objectModelSource name expected

end LeanC.Clight
