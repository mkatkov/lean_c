import RocqModels
import LeanC.Clight.Float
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

namespace IntegerModel
open IntKind RingOp DivOp UnaryIntOp BitOp CmpOp ShiftOp IntTree IntState List
open Model (zmod floorDiv bind1 bind2)
private abbrev zadd (x y : Int) := x + y
private abbrev zsub (x y : Int) := x - y
private abbrev zneg (x : Int) := -x
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev toZ := Int.ofNat
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev declKind := @Prod.fst IntKind Int
private abbrev declValue := @Prod.snd IntKind Int
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev zmul (x y : Int) := x * y
private abbrev zquot := Int.tdiv
private abbrev zrem := Int.tmod
private abbrev zeroZ (z : Int) := decide (z = 0)
private abbrev sameZ (x y : Int) := decide (x = y)
private abbrev either := Bool.or
private abbrev both := Bool.and
private abbrev naturalBits := Int.toNat
private abbrev andBits := Nat.land
private abbrev orBits := Nat.lor
private abbrev xorBits := Nat.xor
private abbrev lessZ (x y : Int) := decide (x < y)
private abbrev boolNot := Bool.not
private abbrev powerTwo (n : Nat) : Nat := 2 ^ n
@[match_pattern] private abbrev intState := IntState.mk
private abbrev group (n : Nat) := n / 8
private abbrev member (n : Nat) := n % 8
private abbrev byteCode := Char.toNat
private abbrev letters := String.toList

example (k : IntKind) : span k = (integer_shared% "span") := by rfl
example (k : IntKind) : lowerBound k = (integer_shared% "lowerBound") := by rfl
example (k : IntKind) (z : Int) : convertInt k z = (integer_shared% "convertInt") := by rfl
example (k : IntKind) : promoteInt k = (integer_shared% "promoteInt") := by rfl
example (a b : IntKind) : commonInt a b = (integer_shared% "commonInt") := by rfl
example (op : RingOp) (x y : Int) : ringValue op x y = (integer_shared% "ringValue") := by rfl
example (op : DivOp) (x y : Int) : divValue op x y = (integer_shared% "divValue") := by rfl
example (k : IntKind) (x y : Int) : invalidDiv k x y = (integer_shared% "invalidDiv") := by rfl
example (op : DivOp) (k : IntKind) (x y : Int) : divideValues op k x y = (integer_shared% "divideValues") := by rfl
example (op : DivOp) (k : IntKind) (x y : Int) : divisionAt op k x y = (integer_shared% "divisionAt") := by rfl
example (op : UnaryIntOp) (k : IntKind) : unaryResultKind op k = (integer_shared% "unaryResultKind") := by rfl
example (b : Bool) : truthInt b = (integer_shared% "truthInt") := by rfl
example (x : Int) : complementValue x = (integer_shared% "complementValue") := by rfl
example (op : BitOp) (x y : Nat) : bitValue op x y = (integer_shared% "bitValue") := by rfl
example (k : IntKind) (x : Int) : unsignedBits k x = (integer_shared% "unsignedBits") := by rfl
example (op : BitOp) (k : IntKind) (x y : Int) : bitAt op k x y = (integer_shared% "bitAt") := by rfl
example (op : CmpOp) (x y : Int) : compareValues op x y = (integer_shared% "compareValues") := by rfl
example (op : CmpOp) (k : IntKind) (x y : Int) : compareAt op k x y = (integer_shared% "compareAt") := by rfl
example (k : IntKind) : width k = (integer_shared% "width") := by rfl
example (x y q r : Int) : floorPair x y q r = (integer_shared% "floorPair") := by rfl
example (n : Int) : shiftScale n = (integer_shared% "shiftScale") := by rfl
example (k : IntKind) (n : Int) : countOK k n = (integer_shared% "countOK") := by rfl
example (t : IntTree) : integerKind t = (integer_shared% "integerKind") := by cases t <;> rfl
example (k : IntKind) (z : Int) : checkInt k z = (integer_shared% "checkInt") := by rfl
example (k : IntKind) (z : Int) : finishInt k z = (integer_shared% "finishInt") := by rfl
example (op : UnaryIntOp) (k : IntKind) (x : Int) : unaryAt op k x = (integer_shared% "unaryAt") := by rfl
example (op : ShiftOp) (k : IntKind) (x n : Int) : shiftValues op k x n = (integer_shared% "shiftValues") := by rfl
example (op : ShiftOp) (k : IntKind) (x n : Int) : shiftAt op k x n = (integer_shared% "shiftAt") := by rfl
example (op : RingOp) (k : IntKind) (x y : Int) : ringAt op k x y = (integer_shared% "ringAt") := by rfl
example (k : IntKind) : kindNumber k = (integer_shared% "kindNumber") := by rfl
example (k : IntKind) (entry : IntKind × Int) : readDeclared k entry = (integer_shared% "readDeclared") := by rfl
example (lookup : Nat → Option (IntKind × Int)) (t : IntTree) : intMeaning lookup t = (integer_shared% "intMeaning") := by cases t <;> rfl
example (n : Nat) : kindOfNumber n = (integer_shared% "kindOfNumber") := by rfl
example (s : IntState) : currentNumber s = (integer_shared% "currentNumber") := by rfl
example (s : IntState) (bit : Nat) : addDigit s bit = (integer_shared% "addDigit") := by rfl
example (s : IntState) (make : IntTree → IntTree) : unaryTop s make = (integer_shared% "unaryTop") := by rfl
example (s : IntState) (k : IntKind) : castTop s k = (integer_shared% "castTop") := by rfl
example (s : IntState) (g : Nat) (k : IntKind) : readIntOp s g k = (integer_shared% "readIntOp") := by rfl
example (s : IntState) (make : IntTree → IntTree → IntTree) : binaryTop s make = (integer_shared% "binaryTop") := by rfl
example (s : IntState) (op : RingOp) : ringTop s op = (integer_shared% "ringTop") := by rfl
example (c : Nat) (s : IntState) : intStep c s = (integer_shared% "intStep") := by rfl
example (w : List Char) (s : IntState) : intScan w s = (integer_shared% "intScan") := by cases w <;> rfl
example (w : String) : decodeInt w = (integer_shared% "decodeInt") := by rfl
example (lookup : Nat → Option (IntKind × Int)) (w : String) : intWordValue lookup w = (integer_shared% "intWordValue") := by rfl
end IntegerModel

namespace FloatModel
open IntegerModel IntegerModel.IntKind IntegerModel.IntTree BinaryFloatFormat
open Model (bind1)
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev None {α} := @Option.none α

example (fmt : BinaryFloatFormat) : floatBitsKind fmt = (float_shared% "floatBitsKind") := rfl
example (fmt : BinaryFloatFormat) (t : IntTree) :
    readFloatBits fmt t = (float_shared% "readFloatBits") := rfl
example (fmt : BinaryFloatFormat) (w : String) :
    floatLiteralBits fmt w = (float_shared% "floatLiteralBits") := rfl
end FloatModel

end LeanC.Clight
