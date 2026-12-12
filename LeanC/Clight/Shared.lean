import RocqModels
import LeanC.Clight.Model
import Lean

namespace LeanC.Clight
open Lean Elab Term

/-- Read the complete body of a named Gallina definition in the model's common
functional syntax. Rocq and Lean elaborate the body against their native
integer, syntax-tree and option types. -/
private def sharedBody (model : String) (name : StrLit) (expected : Expr) : TermElabM Expr := do
  let candidates := ["Definition", "Fixpoint"].flatMap fun keyword =>
    (model.splitOn ("\n" ++ keyword ++ " " ++ name.getString ++ " ")).drop 1
  let [tail] := candidates | throwError "expected one model declaration named {name}"
  let decl :: _ :: _ := tail.splitOn ".\n" | throwError "unterminated declaration {name}"
  let [_, body] := decl.splitOn ":=" | throwError "expected one definition body for {name}"
  let source := body.trimAscii.copy
  -- Gallina closes a top-level pattern match with an explicit end.
  let source := if source.startsWith "match " && source.endsWith "end" then (source.dropEnd 3).copy else source
  match Parser.runParserCategory (← getEnv) `term source with
  | .ok stx => elabTerm stx expected
  | .error message => throwError "could not parse shared definition {name}: {message}"

elab "i32_shared% " name:str : term <= expected => sharedBody modelSource name expected
elab "integer_shared% " name:str : term <= expected => sharedBody integerModelSource name expected

elab "float_shared% " name:str : term <= expected => sharedBody floatModelSource name expected

elab "object_shared% " name:str : term <= expected => sharedBody objectModelSource name expected


/- Keep checking the legacy interpreter and decoder against the native Lean
equations until the Rocq clients are retired. These checks have no role in
the native lowering proof. -/
namespace Model
open Op Tree Kind State List
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev zadd := Int.add
private abbrev zsub := Int.sub
private abbrev zmul := Int.mul
private abbrev zquot := Int.tdiv
private abbrev zrem := Int.tmod
private abbrev zneg := Int.neg
private abbrev toZ := Int.ofNat
private abbrev leZ (x y : Int) := decide (x ≤ y)
private abbrev zeroZ (z : Int) := decide (z = 0)
private abbrev both := Bool.and

@[match_pattern] private abbrev state := State.mk
private abbrev byteCode := Char.toNat
private abbrev letters := String.toList

example (z : Int) : checked z = (i32_shared% "checked") := by rfl
example (f : α → Option β) (x : Option α) : bind1 f x = (i32_shared% "bind1") := by rfl
example (f : α → α → Option β) (x y : Option α) : bind2 f x y = (i32_shared% "bind2") := by rfl
example (x y result : Int) : division x y result = (i32_shared% "division") := by rfl
example (op : Op) (a s m q r : α) : chooseOp op a s m q r = (i32_shared% "chooseOp") := by rfl
example (op : Op) (x y : Int) : applyOp op x y = (i32_shared% "applyOp") := by rfl
example (z : Int) : checkedNeg z = (i32_shared% "checkedNeg") := by rfl
example (z : Int) : checkedByte z = (i32_shared% "checkedByte") := by rfl
example (z : Int) : byteValue z = (i32_shared% "byteValue") := by rfl
example (t : Tree) : resultKind t = (i32_shared% "resultKind") := by rfl
example (lookup : Nat → Option Int) (t : Tree) : meaning lookup t = (i32_shared% "meaning") := by cases t <;> rfl
example (s : State) : magnitude s = (i32_shared% "magnitude") := by rfl
example (bit : Nat) (s : State) : digit bit s = (i32_shared% "digit") := by rfl
example (leaf : Nat → Tree) (s : State) : push leaf s = (i32_shared% "push") := by rfl
example (n : Nat) : positiveLit n = (i32_shared% "positiveLit") := by rfl
example (n : Nat) : negativeLit n = (i32_shared% "negativeLit") := by rfl
example (operation : Tree → Tree) (s : State) : unary operation s = (i32_shared% "unary") := by rfl
example (op : Op) (s : State) : pairOp op s = (i32_shared% "pairOp") := by rfl
example (c : Nat) (s : State) : wireStep c s = (i32_shared% "wireStep") := by rfl
example (w : List Char) (s : State) : scan w s = (i32_shared% "scan") := by cases w <;> rfl
example (w : String) : decode w = (i32_shared% "decode") := by rfl
example (lookup : Nat → Option Int) (w : String) : wordValue lookup w = (i32_shared% "wordValue") := by rfl
end Model

end LeanC.Clight
