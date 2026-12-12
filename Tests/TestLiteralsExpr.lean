import LeanC.Clight.SharedAggregates
import LeanC.Types
import LeanC.TypeClasses
import LeanC.Arrays
import LeanC.Context
import LeanC.Literals
import LeanC.Variables
import LeanC.Ops
import LeanC.Expr
import LeanC.Clight.Scalar
import LeanC.Clight.Integer
import LeanC.Clight.ScalarExpr
import LeanC.Stmt
import LeanC.Func

open Lean IO

/-!
# Tests + stdlib pilot for literals + expressions (T6+T7)

Location choice (T6 agent's choice, one place): `Tests/` (this file) —
no new top-level `Stdlib/` dir to keep the draft's import closure small.
See friction F7.

Pilot (friction discovery, not coverage):
- `add2`: pure `binop` (`1 + 2`).
- `hello`: `strLit` in pool + `puts` call.
- `aget`: table access with an index in `Fin 4`.
- `map_step`: single-iteration body `y = x + 1` via `emitAssign`.
- Per-op typing: U32 `add` preserves, `lt` returns signed `I32`.

Costs (if any) are assigned per resource type via `CContext.setResource`
+ `CResource` instances (see `Examples/Resources.lean`) — no hardwired
bounds here; this file checks syntax + emission.
-/

namespace TestLiteralsExpr

open LeanC

/-- Dummy scope context is `DraftCtx` (empty). -/
def ctx0 : DraftCtx := emptyDraft

/-! ## T7 checks: pure vs allocating literals -/

/-- `intLit` fits check still holds. -/
example : litFitsType (α := CIntType .I32 true) (.intLit .I32 true 42 rfl) = true := by
  decide

section
open Clight Clight.IntegerModel Clight.IntegerModel.IntKind
variable {Γ : Type} [CContext Γ] {Input : Type} {env : Input → IntegerBindings}

/-- The public operator and the checked word agree on byte multiplication's result type. -/
example (byte : CExpr Γ CUInt8Type) : CExpr Γ CInt32Type := .binop CMulOp.mul byte byte
example (byte : CExpr Γ CUInt8Type) : True := by
  fail_if_success have _ : CExpr Γ CUInt8Type := .binop CMulOp.mul byte byte
  trivial
example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) u8 20).ring .productOp
      (CheckedInteger.literal u8 20)).term.tree.word = some 400 :=
  ((CheckedInteger.literal u8 20).ring .productOp (CheckedInteger.literal u8 20)).word_correct.2.2 x

/-- This narrowing crosses the signed boundary. Widening must retain the sign. -/
example (x : Input) :
    let a := (CheckedInteger.literal (Γ := Γ) (env := env) u64 255).cast s8
    intWordValue (env x) (a.cast s64).term.tree.word = some (-1) :=
  ((CheckedInteger.literal u64 255).cast s8 |>.cast s64).word_correct.2.2 x

example (a : CheckedInteger Γ env (.fixed s64) f) (b : CheckedInteger Γ env (.fixed u32) g) :
    ((a.common b).2.term.expr : CExpr Γ (CIntType .I64 true)) =
      (b.cast s64).term.expr := rfl

example (x : Input) : intWordValue (env x)
    (CheckedInteger.character (Γ := Γ) (env := env) 255 |>.promote).term.tree.word = some 255 :=
  (CheckedInteger.character 255 |>.promote).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) u32 0).ring .differenceOp
      (CheckedInteger.literal s8 1)).term.tree.word = some 4294967295 :=
  ((CheckedInteger.literal u32 0).ring .differenceOp (CheckedInteger.literal s8 1)).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) s64 7).ring .productOp
      (CheckedInteger.literal u32 9)).term.tree.word = some 63 :=
  ((CheckedInteger.literal s64 7).ring .productOp (CheckedInteger.literal u32 9)).word_correct.2.2 x

example : ringAt .sumOp s64 9223372036854775807 1 = none := by decide

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) s64 (-7)).division .remainder
      (CheckedInteger.literal u32 3)).term.tree.word = some (-1) :=
  ((CheckedInteger.literal s64 (-7)).division .remainder (CheckedInteger.literal u32 3)).word_correct.2.2 x

example (a : CheckedInteger Γ env (.fixed u64) f) (b : CheckedInteger Γ env (.fixed s32) g)
    (safe : ∀ x, DivisionSafe u64 (convertInt u64 (f x)) (convertInt u64 (g x))) (x : Input) :
    intWordValue (env x) (a.division .quotient b safe).term.tree.word =
      some ((convertInt u64 (f x)).tdiv (convertInt u64 (g x))) :=
  (a.division .quotient b safe).word_correct.2.2 x

example (op : DivOp) : divisionAt op s64 (-9223372036854775808) (-1) = none := by cases op <;> rfl
example (op : DivOp) : divisionAt op u64 1 0 = none := by cases op <;> rfl

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) u8 255).unary .complement).term.tree.word = some (-256) :=
  ((CheckedInteger.literal u8 255).unary .complement).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) s8 (-1)).bitwise .bitXor
      (CheckedInteger.literal u64 255)).term.tree.word = some 18446744073709551360 :=
  ((CheckedInteger.literal s8 (-1)).bitwise .bitXor (CheckedInteger.literal u64 255)).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) s32 (-1)).compare .lessThan
      (CheckedInteger.literal u32 1)).term.tree.word = some 0 :=
  ((CheckedInteger.literal s32 (-1)).compare .lessThan (CheckedInteger.literal u32 1)).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) u8 1).shift .shiftLeft
      (CheckedInteger.literal u64 8)).term.tree.word = some 256 :=
  ((CheckedInteger.literal u8 1).shift .shiftLeft (CheckedInteger.literal u64 8)).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) s64 (-3)).shift .shiftRight
      (CheckedInteger.literal u32 1)).term.tree.word = some (-2) :=
  ((CheckedInteger.literal s64 (-3)).shift .shiftRight (CheckedInteger.literal u32 1)).word_correct.2.2 x

example (x : Input) : intWordValue (env x)
    ((CheckedInteger.literal (Γ := Γ) (env := env) u32 4294967295).shift .shiftLeft
      (CheckedInteger.literal s8 1)).term.tree.word = some 4294967294 :=
  ((CheckedInteger.literal u32 4294967295).shift .shiftLeft (CheckedInteger.literal s8 1)).word_correct.2.2 x

example (op : ShiftOp) : shiftAt op u32 1 4294967297 = none := rfl
example (op : ShiftOp) : shiftAt op s64 1 (-1) = none := rfl
example (op : ShiftOp) : shiftAt op u64 1 64 = none := rfl
example : shiftAt .shiftLeft (promoteInt u8) 1 31 = none := rfl
example : shiftAt .shiftLeft s64 (-1) 0 = none := rfl

example (a : CExpr Γ (CIntType .I8 false)) (b : CExpr Γ (CIntType .I64 true)) :
    CExpr Γ (CIntType .I32 true) := CExpr.shift CShlOp.shl a b
end

section LocalObjects
open Clight Clight.ObjectModel Clight.IntegerModel
private def localFrame := ObjectFrame.ofDecls
  [.temp (.integer (.fixed .s32)), .localVar (.floating .binary64), .temp (.integer .character),
   .localVar (.integer (.fixed .u16))]
private def localRef : LocalObjectRef localFrame (.integer (.fixed .u16)) := ⟨3, rfl⟩

-- Source slot three follows one earlier allocation and two temporaries.
example : objectOrdinal (localFrame.slots.map FrameDecl.entry) localRef.slot = 1 := rfl
example : decodeLocalAddress (localFrame.slots.map FrameDecl.word) localRef.word =
    some (.atLocalSlot (localFrame.slots.map FrameDecl.entry) 3 (.scalarInt .u16)) := localRef.address_decodes
example : decodeLocalAddress (localFrame.slots.map FrameDecl.word) (IntTree.intSlot .u8 2).word = none := rfl
example : decodeLocalAddress (localFrame.slots.map FrameDecl.word) (IntTree.intSlot .u8 4).word = none := rfl
end LocalObjects

section FloatBits
open Clight Clight.FloatModel Clight.IntegerModel

-- Negative zero and a signaling NaN survive the shared literal encoding exactly.
example : floatLiteralBits .binary32 (FloatLiteral.mk (fmt := .binary32) 0x80000000).word =
    some 0x80000000 := (FloatLiteral.mk (fmt := .binary32) 0x80000000).word_correct.2
example : floatLiteralBits .binary64 (FloatLiteral.mk (fmt := .binary64) 0x7ff0000000000001).word =
    some 0x7ff0000000000001 := (FloatLiteral.mk (fmt := .binary64) 0x7ff0000000000001).word_correct.2

example : floatLiteralBits .binary32 (IntTree.intLit .u64 0).word = none := by
  rw [floatLiteralBits, decode_word]; rfl
example : floatLiteralBits .binary32 (IntTree.intLit .u32 4294967296).word = none := by
  rw [floatLiteralBits, decode_word]; rfl

-- Halfway cases round toward the even significand on either side of zero.
example : roundInteger .binary32 16777217 = 16777216 := by
  rw [roundInteger_of_binade _ 24 (by decide) (by decide)]; rfl
example : roundInteger .binary32 16777219 = 16777220 := by
  rw [roundInteger_of_binade _ 24 (by decide) (by decide)]; rfl
example : roundInteger .binary32 (-16777219) = -16777220 := by
  rw [roundInteger_of_binade _ 24 (by decide) (by decide)]; rfl
example : roundInteger .binary64 18446744073709551615 = 18446744073709551616 := by
  rw [roundInteger_of_binade _ 63 (by decide) (by decide)]; rfl

variable {Γ : Type} [CContext Γ] {Input : Type} {env : Input → IntegerBindings}
example (a : CheckedInteger Γ env (.fixed .s32) f) :
    (a.toFloat .binary32).term.expr = CExpr.cast a.term.expr .toFloat32 := rfl

example (a : CheckedInteger Γ env (.fixed .s32) f) (input : Input) :
    floatWordValue (env input) (a.toFloat .binary32).term.word =
      some (.roundedValue (roundInteger .binary32 (f input)) (decide (f input < 0))) :=
  (a.toFloat .binary32).word_correct.2.2 input

example (input : Input) : floatWordValue (env input)
    (((CheckedInteger.literal (Γ := Γ) (env := env) .s32 16777216).ring .sumOp
      (CheckedInteger.literal .u8 3)).toFloat .binary32).term.word = some (.roundedValue 16777220 false) :=
  by
    rw [CheckedFloat.word_correct _ |>.2.2 input]
    change some (FloatObservation.roundedValue (roundInteger .binary32 16777219) false) = _
    rw [roundInteger_of_binade _ 24 (by decide) (by decide)]; rfl

-- Subnormals, negative zero, negative fractions and nonfinite inputs.
example : truncateFloat .binary32 (.bitPattern 1) = some 0 := rfl
example : truncateFloat .binary64 (.bitPattern 0x8000000000000000) = some 0 := rfl
example : floatToInt .binary32 .u32 (.bitPattern 0xbf000000) = some 0 := rfl
example : floatToInt .binary32 .u8 (.bitPattern 0xbf800000) = none := rfl
example : floatToInt .binary64 .s64 (.bitPattern 0x7ff0000000000001) = none := rfl
example : floatToInt .binary32 .s32 (.bitPattern 0xff800000) = none := rfl
example : floatToInt .binary32 .s32 (.bitPattern 0x4f000000) = none := rfl
example : floatToInt .binary32 .u32 (.bitPattern 0x4f000000) = some 2147483648 := rfl

-- The real Clight cast converts 300.75 to U32 300 before narrowing it to U8 44.
private def fractional : CheckedFloat Γ env .binary32 (fun _ => .bitPattern 0x43966000) :=
  (FloatLiteral.mk (fmt := .binary32) 0x43966000).checked

example (x : Input) : ScalarModel.scalarWordValueFor .x86_64 (env x)
    (((fractional (Γ := Γ) (env := env)).scalar.toInteger .u8).toFloat .binary64).term.word =
      some (.floatResult (.roundedValue 44 false)) := by
  rw [(((fractional (Γ := Γ) (env := env)).scalar.toInteger .u8).toFloat .binary64).word_correct.2.2 x]
  change some (ScalarModel.ScalarObservation.floatResult (.roundedValue (roundInteger .binary64 44) false)) = _
  rw [roundInteger_of_binade _ 5 (by decide) (by decide)]; rfl

example (a : CheckedFloat Γ env fmt f) (proof : ∀ x, (floatToInt fmt .s64 (f x)).isSome) (x : Input) :
    ScalarModel.scalarWordValueFor .x86_64 (env x) (a.scalar.toInteger .s64 proof).term.word =
      some (.integerResult ((floatToInt fmt .s64 (f x)).get (proof x))) :=
  (a.scalar.toInteger .s64 proof).word_correct.2.2 x
example (a : CheckedFloat Γ env fmt f) (g : Input → Int)
    (truncates : ∀ x, truncateFloat fmt (f x) = some (g x)) (fits : ∀ x, InRange .s8 (g x)) (x : Input) :
    ScalarModel.scalarWordValueFor .x86_64 (env x) (a.scalar.toIntegerExact .s8 g truncates fits).term.word =
      some (.integerResult (g x)) :=
  (a.scalar.toIntegerExact .s8 g truncates fits).word_correct.2.2 x

-- A format change quiets a signaling NaN. An identity cast preserves its bits.
example : changeFormat .binary32 .binary32 (.bitPattern 0xff800001) = .bitPattern 0xff800001 := rfl
example : changeFormat .binary32 .binary64 (.bitPattern 0xff800001) = .bitPattern 0xfff8000020000000 := rfl
example : changeFormat .binary64 .binary32 (.bitPattern 0xfff0000000000001) = .bitPattern 0xffc00000 := rfl
example (a : CheckedScalarExpr Γ env (.floating .binary32) f) (x : Input) :
    ScalarModel.scalarWordValueFor .x86_64 (env x) ((a.floatCast .binary64).floatCast .binary32).term.word =
      some (.floatResult (changeFormat .binary64 .binary32 (changeFormat .binary32 .binary64 (f x)))) :=
  ((a.floatCast .binary64).floatCast .binary32).word_correct.2.2 x
-- Negation preserves a signaling payload. Logical negation tests both signed zeros.
example : negFloat .binary32 (.bitPattern 0x7f800001) = .bitPattern 0xff800001 := rfl
example : negFloat .binary64 (.bitPattern 0x8000000000000000) = .bitPattern 0 := rfl
example : notFloat .binary32 (.bitPattern 0x80000000) = 1 := rfl
example : notFloat .binary64 (.bitPattern 0) = 1 := rfl
example : notFloat .binary64 (.bitPattern 0xfff0000000000001) = 0 := rfl
example : notFloat .binary32 (.bitPattern 0x80000001) = 0 := rfl
example (a : CheckedScalarExpr Γ env (.floating fmt) f) (x : Input) :
    ScalarModel.scalarWordValueFor .x86_64 (env x) a.floatNeg.floatNot.term.word =
      some (.integerResult (notFloat fmt (negFloat fmt (f x)))) :=
  a.floatNeg.floatNot.word_correct.2.2 x
-- The greatest finite binary64 value compares below binary32 positive infinity.
example : compareFormats .greaterThan .binary32 .binary64 (.bitPattern 0x7f800000)
    (.bitPattern 0x7fefffffffffffff) = 1 := rfl
example : compareFormats .equalTo .binary32 .binary64 (.bitPattern 0x80000000) (.bitPattern 0) = 1 := rfl
example : compareFloat .differentFrom .binary32 (.bitPattern 0x7f800001) (.bitPattern 0x7f800001) = 1 := rfl
example : compareFloat .atMost .binary64 (.bitPattern 0xfff8000000000001) (.bitPattern 0) = 0 := rfl
example : compareFloat .greaterThan .binary32 (.bitPattern 0x80000001) (.bitPattern 0xbf800000) = 1 := rfl
-- The public constructor works on arbitrary computed operands, and its I32 result
-- can itself become an operand of another checked comparison.
example (a : CheckedScalarExpr Γ env (.floating src) f) (b : CheckedScalarExpr Γ env (.floating dst) g) (x : Input) :
    ScalarModel.scalarWordValueFor .x86_64 (env x) (CheckedScalarExpr.floatCompare .lessThan a.floatNeg b).term.word =
      some (.integerResult (compareFormats .lessThan src dst (negFloat src (f x)) (g x))) :=
  (CheckedScalarExpr.floatCompare .lessThan a.floatNeg b).word_correct.2.2 x
example (a : CheckedScalarExpr Γ env (.floating .binary32) f) (b : CheckedScalarExpr Γ env (.floating .binary64) g)
    (x : Input) :
    let c := CheckedScalarExpr.floatCompare .differentFrom a b
    ScalarModel.scalarWordValueFor .x86_64 (env x) (CheckedScalarExpr.floatCompare .equalTo (c.toFloat .binary64) b).term.word =
      some (.integerResult (compareFormats .equalTo .binary64 .binary64
        (integerObservation .binary64 (compareFormats .differentFrom .binary32 .binary64 (f x) (g x))) (g x))) := by
  exact (CheckedScalarExpr.floatCompare .equalTo ((CheckedScalarExpr.floatCompare .differentFrom a b).toFloat .binary64) b).word_correct.2.2 x
-- Exact cancellation, signed zero, invalid products and signaling-NaN priority.
example : floatRingFor .x86_64 .differenceOp .binary32 (.bitPattern 0x3f800000) (.bitPattern 0x3f800000) = .bitPattern 0 := rfl
example : floatRingFor .x86_64 .sumOp .binary64 (.bitPattern 0x8000000000000000) (.bitPattern 0x8000000000000000) =
    .bitPattern 0x8000000000000000 := rfl
example : floatRingFor .x86_64 .productOp .binary32 (.bitPattern 0x80000000) (.bitPattern 0x3f800000) =
    .bitPattern 0x80000000 := rfl
example : floatRingFor .aarch64 .productOp .binary32 (.bitPattern 0) (.bitPattern 0x7f800000) = .bitPattern 0x7fc00000 := rfl
example : floatRingFor .aarch64 .differenceOp .binary32 (.bitPattern 0x7fc00001) (.bitPattern 0xff800002) =
    .bitPattern 0xffc00002 := rfl
example (target : FloatTarget) (op : RingOp) (a : CheckedScalarExpr Γ env (.floating src) f target) (b : CheckedScalarExpr Γ env (.floating dst) g target)
    (x : Input) : ScalarModel.scalarWordValueFor target (env x) (CheckedScalarExpr.floatArithmetic op a b.floatNeg).term.word =
      some (.floatResult (floatRingFormatsFor target op src dst (f x) (negFloat dst (g x)))) :=
  (CheckedScalarExpr.floatArithmetic op a b.floatNeg).word_correct.2.2 x
example : floatQuotientFor .x86_64 .binary32 (.bitPattern 0x3f800000) (.bitPattern 0x80000000) = .bitPattern 0xff800000 := rfl
example : floatQuotientFor .aarch64 .binary64 (.bitPattern 0) (.bitPattern 0) = .bitPattern 0x7ff8000000000000 := rfl
example (target : FloatTarget) (a : CheckedScalarExpr Γ env (.floating src) f target) (b : CheckedScalarExpr Γ env (.floating dst) g target) (x : Input) :
    ScalarModel.scalarWordValueFor target (env x) (a.floatDivide b).term.word =
      some (.floatResult (floatQuotientFormatsFor target src dst (f x) (g x))) :=
  (a.floatDivide b).word_correct.2.2 x
example : floatRingFor .x86_64 .productOp .binary32 (.bitPattern 0) (.bitPattern 0x7f800000) =
    .bitPattern 0xffc00000 := rfl
example : floatRingFor .x86_64 .differenceOp .binary32 (.bitPattern 0x7fc00001) (.bitPattern 0xff800002) =
    .bitPattern 0x7fc00001 := rfl
example : floatQuotientFor .x86_64 .binary64 (.bitPattern 0) (.bitPattern 0) =
    .bitPattern 0xfff8000000000000 := rfl
end FloatBits

/-! ## Pilot: add2 (binop) -/

/-- `add2` expr: `1 + 2` (signed I32). -/
def add2Expr : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 1 rfl) rfl)
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 2 rfl) rfl)

/-- `add2` as a func-proof: declared `(1, 0)` covers body `(1, 0)`
(N1 parametric `fun _ => K`; program-as-proof: the `bodyLeDeclared`
proof IS the spec certificate). P1-A2: built via `mkFuncWithBody`
(`calls/nested/bodySrc` computed, not listed). -/
def add2Func : CFunc :=
  mkFuncWithBody "add2" add2Expr (fun _ => 1) (fun _ => 0)
    ⟨fun _ => Nat.le_refl _, fun _ => Nat.le_refl _⟩

/-- `puts` external spec used by `helloCall` (`declared 10/0`, N1
`fun _ => K`). P1-A2: leaf via `mkLeafFunc`. -/
def putsFunc : CFunc :=
  mkLeafFunc "puts" (fun _ => 10) (fun _ => 0)

/-! ## Per-op typing: U32 `add` preserves, `lt` returns signed `I32` -/

/-- Unsigned `1u + 2u`: `add` on `CUInt32Type` yields `CUInt32Type`. -/
def uaddExpr : CExpr DraftCtx CUInt32Type :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CUInt32Type) (.intLit .I32 false 1 rfl) rfl)
    (CExpr.lit (α := CUInt32Type) (.intLit .I32 false 2 rfl) rfl)

/-- Comparing unsigned yields signed `I32`, not unsigned. -/
def ultExpr : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.binop CLtOp.lt
    (CExpr.lit (α := CUInt32Type) (.intLit .I32 false 1 rfl) rfl)
    (CExpr.lit (α := CUInt32Type) (.intLit .I32 false 2 rfl) rfl)

example : (emitExpr ultExpr) = "(1u < 2u)" := rfl

section BytePromotion
open Clight

private abbrev noSlots := fun (_ : Unit) (_ : Nat) => (none : Option Int)
private def byte (n : Nat) (bound : n < 256 := by decide) :=
  CheckedScalar.byteLit (Γ := DraftCtx) (env := noSlots) n bound

-- The raw operator infers the promoted type even in the absence of an expected result.
private def rawByteSum := CExpr.binop CAddOp.add (byte 250).expr (byte 10).expr
example : CExpr DraftCtx CInt32Type := rawByteSum
example : True := by
  fail_if_success have _ : CExpr DraftCtx CUInt8Type := rawByteSum
  fail_if_success have _ := CheckedScalar.byteLit (Γ := DraftCtx) (env := noSlots) 300
  trivial

example : Model.wordValue (noSlots ()) ((byte 250).add (byte 10)).tree.word = some 260 ∧
    Model.wordValue (noSlots ()) ((byte 250).add (byte 10)).narrow.tree.word = some 4 :=
  CheckedScalar.byte_add_and_narrow (byte 250) (byte 10) ()

end BytePromotion

/-! ## P2 E3b/c hardening: valid casts + struct fields (enforcing, not culture) -/

/-- P2 E3b positive: `widen` I8→I16 typechecks; `cast e (fun _ _ => True)`
no longer elaborates (second arg must be `ValidCast`). -/
def i8One : CExpr DraftCtx (CIntType .I8 true) :=
  CExpr.lit (α := CIntType .I8 true) (.intLit .I8 true 1 rfl) rfl

def i16FromI8 : CExpr DraftCtx (CIntType .I16 true) :=
  CExpr.cast i8One .widen8_16

example : emitExpr i16FromI8 = "((int16_t)(((int8_t)1)))" := rfl

/-- An extension declares its field types before it can supply a membership witness. -/
inductive PairI32 where
| mk : PairI32
instance : IsCType PairI32 where isCType := True
instance : CFieldTypes PairI32 where fieldType i := [CInt32Type][i]?
instance : HasStructField PairI32 0 CInt32Type where declared := rfl

abbrev PairCtx := ScopedDraft [PairI32]

def pairBase : CVarRef PairCtx PairI32 := ⟨0, rfl⟩
def pairVar : CExpr PairCtx PairI32 := CExpr.var pairBase
def pairField0 : CExpr PairCtx (CIntType .I32 true) :=
  CExpr.field pairVar 0

example : emitExpr pairField0 = "x0.f0" := rfl

namespace AggregateProjection
open LeanC.Clight

private abbrev Fields := [CCharType Unit, CInt32Type]
private def record : CStructType Fields (some 3) :=
  (CStructType.cons (CCharType Unit) (CStructType.cons CInt32Type .nil)).named 3
private def alternatives : CUnionType Fields (some 3) :=
  .mk (.cons (CCharType Unit) (.cons CInt32Type .nil))
private def counter : ScalarMemberDecl := ⟨.integer (.fixed .s32), false⟩
private def sample (isUnion : Bool) : AggregateDecl :=
  if isUnion then .ofUnion alternatives else .ofStruct record
private def second (isUnion : Bool) : AggregateMemberRef (sample isUnion) counter :=
  by cases isUnion <;> exact ⟨1, rfl, by decide⟩
private def base : CVarRef (ScopedDraft [DeclaredAggregate (sample false) true]) (DeclaredAggregate (sample false) true) :=
  ⟨0, rfl⟩

example : CExpr (ScopedDraft [DeclaredAggregate (sample false) true]) (CTypeQualificationVolatile CInt32Type) :=
  (second false).localExpr base
example : ObjectModel.decodeProjection false true (sample false).words (second false).word =
    some (.plainProjection (.scalarInt .s32) true 4) := (second false).projection_decodes true
example : ObjectModel.decodeProjection true false (sample true).words (second true).word =
    some (.plainProjection (.scalarInt .s32) false 0) := (second true).projection_decodes false
example (r : AggregateMemberRef (sample false) ⟨.integer (.fixed .u8), false⟩) : r.slot ≠ 1 := by
  intro wrong
  have membership := r.declared
  rw [wrong] at membership
  have tags := congrArg (Option.map ScalarMemberDecl.word) membership
  exact (by decide : some counter.word ≠ some (ScalarMemberDecl.word ⟨.integer (.fixed .u8), false⟩)) tags
example : ¬ HasStructField (DeclaredAggregate (sample false) false) 2 CInt32Type :=
  fun h => by have bad := h.declared; contradiction

private abbrev Inner := CStructType Fields (some 3)
private abbrev Choice := CUnionType [Inner, CUInt16Type] (some 4)
private def choice : Choice := .mk (.cons Inner (.cons CUInt16Type .nil))
private abbrev Outer := CStructType [CUInt8Type, Choice] (some 5)
private def outer : Outer := (CStructType.cons CUInt8Type (CStructType.cons Choice .nil)).named 5

-- Each projection uses the actual declaration that determined the type of its base.
example (x : CExpr (ScopedDraft [Outer]) Outer) : CExpr (ScopedDraft [Outer]) CInt32Type :=
  record.field (choice.field (outer.field x 1) 0) 1

example (x : CExpr (ScopedDraft [Inner]) Inner) : CExpr (ScopedDraft [Inner]) CInt32Type :=
  by
    let i : Fin 2 := ⟨1, by decide⟩
    exact ((AggregateDecl.ofStruct record).member i).structExpr record x

example : DeclaredAggregate (.ofStruct record) false = Inner := rfl
end AggregateProjection

namespace NativeBitfield
open LeanC.Clight

private abbrev Carrier := CTypeQualificationVolatile CUInt32Type
private abbrev Bits := CBitfield Carrier 3
private abbrev Inner := CStructType [CUInt8Type, Bits] (some 0)
private abbrev Choice := CUnionType [Inner, CInt16Type] (some 1)
private abbrev Outer := CStructType [CUInt8Type, Choice] (some 2)
private def outer : Outer := (CStructType.cons _ (.cons _ .nil)).named 2
private def base : CVarRef (ScopedDraft [Outer]) Outer := ⟨0, rfl⟩
private def term : CExpr (ScopedDraft [Outer]) (CTypeQualificationVolatile CInt32Type) :=
  let unionField := outer.field (.var base) 1 (α := Choice)
  let innerField := (CUnionType.mk (.cons Inner (.cons CInt16Type .nil)) : Choice).field unionField 0 (α := Inner)
  CExpr.bitfield innerField 1 (α := Carrier) (n := 3) (valid := by decide) rfl

private theorem selected : LocalSelection base term [1,0,1] := by
  letI : HasStructField Outer 1 Choice := ⟨rfl⟩
  letI : HasStructField Choice 0 Inner := ⟨rfl⟩
  letI : HasStructField Inner 1 Bits := ⟨rfl⟩
  letI : CFieldResult Bits (CTypeQualificationVolatile CInt32Type) :=
    .bitfield (inferInstance : CBitfieldCarrier Carrier) 3 (by decide)
  exact .field (.field (.field .here 1 Choice) 0 Inner) 1 Bits

private abbrev pair {α β : Type} := @Prod.mk α β
private abbrev declarationWord := CompositeEncoding.mk
open List
private def exampleRows : List CompositeEncoding := object_shared% "nestedFieldExample"

-- Both kernels use the same fixture. The rows come from the original source
-- types and the field ordinals and result come from the actual source term.
example : (selected.fromStruct outer).map FieldRequest.declarations = some exampleRows := rfl
example : (selected.fromStruct outer).map (fun r => (r.selection.rootSlot, r.selection.path, r.result)) =
    some ("Q", ["1Q", "Q", "1Q"], ("V4", "")) := rfl

private abbrev Vol (α : Type) [IsCType α] := CTypeQualificationVolatile α
private def volatileBase : CVarRef (ScopedDraft [Vol Outer]) (Vol Outer) := ⟨0, rfl⟩

private def inheritedByte : CExpr (ScopedDraft [Vol Outer]) (Vol CUInt8Type) :=
  letI : HasStructField (Vol Outer) 1 (Vol Choice) := ⟨rfl⟩
  letI : HasStructField (Vol Choice) 0 (Vol Inner) := ⟨rfl⟩
  letI : HasStructField (Vol Inner) 0 (Vol CUInt8Type) := ⟨rfl⟩
  let choice : CExpr _ (Vol Choice) := .field (.var volatileBase) 1
  let inner : CExpr _ (Vol Inner) := .field choice 0
  .field inner 0

private theorem inherited : LocalSelection volatileBase inheritedByte [1,0,0] := by
  letI : HasStructField (Vol Outer) 1 (Vol Choice) := ⟨rfl⟩
  letI : HasStructField (Vol Choice) 0 (Vol Inner) := ⟨rfl⟩
  letI : HasStructField (Vol Inner) 0 (Vol CUInt8Type) := ⟨rfl⟩
  apply LocalSelection.field (path := [1,0]) (α := Vol CUInt8Type) (β := Vol Inner) _ 0 (Vol CUInt8Type)
  apply LocalSelection.field (path := [1]) (α := Vol Inner) (β := Vol Choice) _ 0 (Vol Inner)
  exact .field .here 1 (Vol Choice)

example : (inherited.fromStruct outer true).map (fun r => (r.volatileRoot, r.selection.path, r.result)) =
    some (true, ["1Q", "Q", "Q"], ("V1", "")) := rfl

example (x : CExpr (ScopedDraft []) (Vol (CUnionType [CBitfield CUInt32Type 3] (some 8)))) :
    CExpr (ScopedDraft []) (Vol CInt32Type) :=
  CExpr.bitfield x 0 (α := Carrier) (n := 3) (valid := by decide) rfl

example : IsStructType (CBitfield CUInt8Type 0 true) := inferInstance
example : CUnionType [CBitfield CUInt16Type 16, CBitfield CUInt16Type 0 true] :=
  .ofFields (.cons _ (.cons _ .nil))
example : True := by
  fail_if_success have _ : IsStructType (CBitfield CUInt8Type 9) := inferInstance
  fail_if_success have _ : IsStructType (CBitfield CUInt8Type 0) := inferInstance
  fail_if_success have _ : IsStructType (CBitfield CUInt64Type 1) := inferInstance
  fail_if_success have _ : IsCType (CBitfield CUInt8Type 0 true) := inferInstance
  trivial
end NativeBitfield

namespace InitializedFields
open LeanC.Clight LeanC.Clight.ObjectModel

private abbrev LeftBits := CBitfield CUInt8Type 3
private abbrev RightBits := CBitfield CInt8Type 3
private abbrev PairType := CStructType [LeftBits, RightBits] (some 0)
private def decl : PairType := (CStructType.cons _ (.cons _ .nil)).named 0
private def root : CVarRef (ScopedDraft [PairType]) PairType := ⟨0, rfl⟩
private def left : CExpr (ScopedDraft [PairType]) CInt8Type :=
  CExpr.bitfield (.var root) 0 (α := CUInt8Type) (n := 3) (valid := by decide) rfl
private def right : CExpr (ScopedDraft [PairType]) CInt8Type :=
  CExpr.bitfield (.var root) 1 (α := CInt8Type) (n := 3) (valid := by decide) rfl

private instance : HasStructField PairType 0 LeftBits := ⟨rfl⟩
private instance : HasStructField PairType 1 RightBits := ⟨rfl⟩
private instance : CFieldResult LeftBits CInt8Type := .bitfield (inferInstance : CBitfieldCarrier CUInt8Type) 3 (by decide)
private instance : CFieldResult RightBits CInt8Type := .bitfield (inferInstance : CBitfieldCarrier CInt8Type) 3 (by decide)
private def leftRead : FieldReadOf left := .field (.var root) 0 LeftBits (.sliceRead .u8 3)
private def rightRead : FieldReadOf right := .field (.var root) 1 RightBits (.sliceRead .s8 3)
private theorem leftPath : LocalSelection root left [0] := .field .here 0 LeftBits
private theorem rightPath : LocalSelection root right [1] := .field .here 1 RightBits

private abbrev pair {α β : Type} := @Prod.mk α β
private abbrev declarationWord := CompositeEncoding.mk
open List
private def rows : List CompositeEncoding := object_shared% "fieldReadExample"

example : (leftRead.fromStruct decl false leftPath).map (fun q => (q.declarations, q.root.tag,
    q.selection.rootSlot, q.selection.path, q.result, q.memberWord)) =
    some (rows, "Q", "Q", ["Q"], ("F0",""), ("B1","11Q")) := rfl
example : (rightRead.fromStruct decl false rightPath).map (fun q => (q.declarations, q.root.tag,
    q.selection.rootSlot, q.selection.path, q.result, q.memberWord)) =
    some (rows, "Q", "Q", ["1Q"], ("F0",""), ("B0","11Q")) := rfl
example : leftRead.value 0 63 = some 7 ∧ rightRead.value 3 63 = some (-1) := ⟨rfl, rfl⟩
example : rightRead.value 6 63 = none ∧ rightRead.value 3 256 = none := ⟨rfl, rfl⟩
example : fieldReadOf (.bitField .u8 3 true false) = none ∧ fieldReadOf (.bitField .u8 3 false true) = none :=
  ⟨rfl, rfl⟩
end InitializedFields

namespace StaticLiteralStorage
open LeanC.Clight

private def utf8 : CheckedStaticLiteral := ⟨.string "é", by decide⟩
private def table : CheckedStaticLiteral := ⟨.table .s16 #v[-32768, 2, 32767] (by decide), by decide⟩

example : (StaticLiteral.string "é").values = [195, 169, 0] := rfl
example : stringExtent "" = 1 := rfl
example : stringBytes (String.ofList ['a', Char.ofNat 0, 'b']) = [97, 0, 98, 0] := rfl
example : emitString (String.ofList [Char.ofNat 0, '7', '"', Char.ofNat 92]) = "\"\\0007\\042\\134\"" := rfl
example : ObjectModel.decodeStorage utf8.source.form utf8.source.words = some [195, 169, 0] := utf8.word_correct
example : ObjectModel.staticElement utf8.source.form utf8.source.words (CheckedStaticLiteral.indexWord 2) = some 0 :=
  utf8.index_correct ⟨2, by decide⟩
example : ObjectModel.staticElement table.source.form table.source.words (CheckedStaticLiteral.indexWord 0) = some (-32768) :=
  table.index_correct ⟨0, by decide⟩
example : CExpr DraftCtx CInt16Type := table.indexExpr DraftCtx ⟨0, by decide⟩

end StaticLiteralStorage

/-! ## Pilot: hello (str literal in pool + puts call) -/

/-- `hello` literal: `"hello"` (5 chars). -/
def helloLit : CLiteral (CGlobalStaticMemoryBlock (CCharType Unit) 6) :=
  CLiteral.strLit "hello" rfl

/-- `hello` pool entry: 6 bytes including the terminator. -/
def helloEntry : LiteralPoolEntry :=
  { ty := CGlobalStaticMemoryBlock (CCharType Unit) 6, cells := 6 }

/-- `hello` pool has exactly 1 entry. -/
def helloPool : List LiteralPoolEntry := [helloEntry]

example : helloPool.length = 1 := rfl

/-- `hello` call: `puts("hello")` returning I32.

N1 parametric: `call` stores `argTime/argMem` + `declaredTime/declaredMem`
as `Nat → Nat` (here const `fun _ => 1`/`6` for the single `"hello"` arg
+ external `puts` spec `fun _ => 10`/`fun _ => 0`, discharged by
`Program.callResolves`). Emission unchanged. Checked construction via
`mkCallWithRaw` computes `1`/`6` from `[.strLit "hello"]`; the explicit
form below is the leaf/external spelling (`fun _ => K`). -/
def helloCall : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.call "puts" ["\"hello\""] (fun _ => 1) (fun _ => 6) (fun _ => 10) (fun _ => 0)

/-- Same call via the checked `RawExpr` path (sums by construction, N1
`declared : Nat → Nat`, P2 E2 first-order proof `by simp`). -/
def helloCallChecked : CExpr DraftCtx (CIntType .I32 true) :=
  mkCallWithRaw "puts" [.strLit "hello"] (by simp [rawArgsFirstOrder, rawCallFnames]) (fun _ => 10) (fun _ => 0)

/-! ## Pilot: aget (guarded index, proof-required) -/

/-- Array base: `{10,20,30,40}` as static table (4 × I32). -/
def agetBase : CExpr DraftCtx
    (CGlobalStaticMemoryBlock (CIntType .I32 true) 4) :=
  CExpr.lit (α := CGlobalStaticMemoryBlock (CIntType .I32 true) 4)
    (.tableLit .I32 true 4 ⟨#[10, 20, 30, 40], by decide⟩ rfl) rfl

def agetExpr : CExpr DraftCtx CInt32Type :=
  CExpr.index agetBase rfl ⟨2, by decide⟩

-- Runtime index operands participate in every traversal, even for a raw
-- call that still needs a callee contract before native certification.
example (n : Nat) (i : CExpr DraftCtx CUInt64Type) :
    let read : CExpr DraftCtx CInt32Type := .indexAt agetBase rfl i
    exprTimeFn read n = exprTimeFn agetBase n + exprTimeFn i n + 1 ∧
    exprMemFn read n = max (exprMemFn agetBase n) (exprMemFn i n) ∧
    exprCalls read = exprCalls i ∧ exprNested read = exprNested i ∧
    emitExpr read = s!"({emitExpr agetBase})[{emitExpr i}]" := ⟨rfl,rfl,rfl,rfl,rfl⟩

example : True := by
  fail_if_success have _ : CExpr DraftCtx CUInt8Type := .indexAt agetBase rfl agetExpr
  fail_if_success have _ : CExpr DraftCtx CInt32Type := .indexAt agetBase rfl agetBase
  trivial

-- Reject a non-representable table element and the C99 empty initializer.
example : litFitsType (α := CGlobalStaticMemoryBlock CUInt8Type 1)
    (.tableLit .I8 false 1 ⟨#[300], rfl⟩ rfl) = false := rfl
example : litFitsType (α := CGlobalStaticMemoryBlock CInt32Type 0)
    (.tableLit .I32 true 0 ⟨#[], rfl⟩ rfl) = false := rfl
example (i : Fin 4) : i.val ≠ 4 := Nat.ne_of_lt i.isLt

/-! ## Pilot: map_step (single-iteration body `y = x + 1`) -/

abbrev MapCtx := ScopedDraft [CInt32Type, CInt32Type]
def mapX : CVarRef MapCtx CInt32Type := ⟨0, rfl⟩
def mapY : CVarRef MapCtx CInt32Type := ⟨1, rfl⟩

-- Ordinary elaboration must reject both a missing slot and a type mismatch.
example : True := by
  fail_if_success have _ : CVarRef DraftCtx CInt32Type := ⟨0, rfl⟩
  fail_if_success have _ : CVarRef (ScopedDraft [CUInt8Type]) CInt32Type := ⟨0, rfl⟩
  trivial

example : (mapX.weaken (β := CUInt8Type)).toNat = 1 := rfl

/-- `x + 1` expr. -/
def mapIncr : CExpr MapCtx (CIntType .I32 true) :=
  CExpr.binop CAddOp.add (CExpr.var mapX)
    (CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 1 rfl) rfl)

def mapStepStmt : String := emitAssign mapY mapIncr

/-! ## T7 checks: tern + call + pool + emit -/

def ternGuard : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 1 rfl) rfl
def ternThen : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 2 rfl) rfl
def ternElse : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.lit (α := CIntType .I32 true) (.intLit .I32 true 3 rfl) rfl
def ternEx : CExpr DraftCtx (CIntType .I32 true) :=
  CExpr.tern ternGuard ternThen ternElse

def assertEq (expected actual : String) : IO Bool :=
  if expected == actual then
    IO.println s!"OK: {actual}" *> pure true
  else
    IO.eprintln s!"FAIL: expected {expected} but got {actual}" *> pure false

def test : IO UInt32 := do
  let mut ok := true
  -- literal emitters
  ok := (← assertEq "42" (emitLit (α := CIntType .I32 true) (.intLit .I32 true 42 rfl))) && ok
  ok := (← assertEq "42u" (emitLit (α := CIntType .I32 false) (.intLit .I32 false 42 rfl))) && ok
  ok := (← assertEq "\"hello\"" (emitLit helloLit)) && ok
  -- expr emitters (Stage A→C sketches)
  ok := (← assertEq "(1 + 2)" (emitExpr add2Expr)) && ok
  ok := (← assertEq "puts(\"hello\")" (emitExpr helloCall)) && ok
  ok := (← assertEq "puts(\"hello\")" (emitExpr helloCallChecked)) && ok
  ok := (← assertEq "(((int32_t[]){10, 20, 30, 40}))[2]" (emitExpr agetExpr)) && ok
  ok := (← assertEq "(1 ? 2 : 3)" (emitExpr ternEx)) && ok
  ok := (← assertEq "x1 = (x0 + 1);" mapStepStmt) && ok
  -- pool accounting
  ok := (← assertEq "1" (toString helloPool.length)) && ok
  IO.println "OK: pure lit; str emit"
  IO.println "OK: expr emitters (binop/tern/call/index)"
  IO.println "OK: per-op typing (unsigned add preserves, lt returns I32)"
  IO.println "OK: pool has 1 entry"
  IO.println "OK: aget with Fin 4 index"
  if ok then
    IO.println "All literals+expr tests passed." *> pure 0
  else
    pure 1

end TestLiteralsExpr
