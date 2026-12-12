import LeanC.Clight.FloatExpr
namespace LeanC.Clight
open IntegerModel FloatModel
open Model (bind1 bind2)

namespace FloatModel
open BinaryFloatFormat IntKind FloatObservation
private abbrev zadd (x y : Int) := x + y
private abbrev zsub (x y : Int) := x - y
private abbrev zmul (x y : Int) := x * y
private abbrev zneg (x : Int) := -x
private abbrev floorDiv (x y : Int) := x / y
private abbrev zmod (x y : Int) := x % y
private abbrev lessZ (x y : Int) := decide (x < y)
private abbrev leZ (x y : Int) := decide (x ≤ y)
private abbrev sameZ (x y : Int) := decide (x = y)
private abbrev zeroZ (x : Int) := decide (x = 0)
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α

inductive FloatClass where
  | ieeeZero (negative : Bool)
  | ieeeFinite (negative : Bool) (mantissa exponent : Int)
  | ieeeInfinity (negative : Bool)
  | ieeeNaN (negative : Bool) (payload : Int)
  deriving DecidableEq
open FloatClass

def fractionSpan (fmt : BinaryFloatFormat) : Int := float_shared% "fractionSpan"
def exponentSpan (fmt : BinaryFloatFormat) : Int := float_shared% "exponentSpan"
def leastExponent (fmt : BinaryFloatFormat) : Int := float_shared% "leastExponent"
def decodeFields (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass := float_shared% "decodeFields"
def decodeBits (fmt : BinaryFloatFormat) (bits : Int) : FloatClass := float_shared% "decodeBits"
private abbrev maxZ := @max Int _
private abbrev magnitudeLog (z : Int) : Int := z.natAbs.log2
private abbrev absZ (z : Int) : Int := z.natAbs
private abbrev toZ := Int.ofNat
private abbrev naturalBits := Int.toNat
private abbrev orBits := Nat.lor

def digitsOf (m : Int) : Int := float_shared% "digitsOf"
def preferredExponent (fmt : BinaryFloatFormat) (m e : Int) : Int := float_shared% "preferredExponent"
def topExponent (fmt : BinaryFloatFormat) : Int := float_shared% "topExponent"
def dropCount (fmt : BinaryFloatFormat) (m e : Int) : Int := float_shared% "dropCount"
def roundedQuotient (m d : Int) : Int := float_shared% "roundedQuotient"
def fitDyadic (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass := float_shared% "fitDyadic"
def fitCarry (fmt : BinaryFloatFormat) (s : Bool) (m e k : Int) : FloatClass := float_shared% "fitCarry"
def normalizeCarry (fmt : BinaryFloatFormat) (s : Bool) (q e : Int) : FloatClass := float_shared% "normalizeCarry"
def roundShift (fmt : BinaryFloatFormat) (s : Bool) (m e k : Int) : FloatClass := float_shared% "roundShift"
def roundAligned (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass := float_shared% "roundAligned"
def alignDyadic (fmt : BinaryFloatFormat) (s : Bool) (m e target : Int) : FloatClass := float_shared% "alignDyadic"
def normalizeDyadic (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass := float_shared% "normalizeDyadic"
def fieldBits (fmt : BinaryFloatFormat) (s : Bool) (frac exp : Int) : Int := float_shared% "fieldBits"
def encodeClass (fmt : BinaryFloatFormat) (c : FloatClass) : Int := float_shared% "encodeClass"
def observationClass (fmt : BinaryFloatFormat) (v : FloatObservation) : FloatClass := float_shared% "observationClass"
def quietPayload (fmt : BinaryFloatFormat) (p : Int) : Int := float_shared% "quietPayload"
def widenPayload (p : Int) : Int := float_shared% "widenPayload"
def narrowPayload (p : Int) : Int := float_shared% "narrowPayload"
def convertPayload (dst : BinaryFloatFormat) (p : Int) : Int := float_shared% "convertPayload"
def convertClass (dst : BinaryFloatFormat) (c : FloatClass) : FloatClass := float_shared% "convertClass"
def crossFormat (src dst : BinaryFloatFormat) (v : FloatObservation) : FloatObservation := float_shared% "crossFormat"
def changeFormat (src dst : BinaryFloatFormat) (v : FloatObservation) : FloatObservation := float_shared% "changeFormat"

def truncatedMagnitude (m e : Int) : Int := float_shared% "truncatedMagnitude"
def signMagnitude (s : Bool) (m : Int) : Int := float_shared% "signMagnitude"
def truncateClass (c : FloatClass) : Option Int := float_shared% "truncateClass"
inductive FloatUnaryOp where | floatNeg | floatNot
private abbrev boolNot := Bool.not
def negClass (c : FloatClass) : FloatClass := float_shared% "negClass"
def negFloat (fmt : BinaryFloatFormat) (v : FloatObservation) : FloatObservation := float_shared% "negFloat"
def classIsZero (c : FloatClass) : Bool := float_shared% "classIsZero"
def notFloat (fmt : BinaryFloatFormat) (v : FloatObservation) : Int := float_shared% "notFloat"

open CmpOp in
def unorderedTest (op : CmpOp) : Bool := float_shared% "unorderedTest"
def classRank (c : FloatClass) : Int := float_shared% "classRank"
def orderInt (x y : Int) : Int := float_shared% "orderInt"
def orderMagnitude (m e n f : Int) : Int := float_shared% "orderMagnitude"
def floatOrder (x y : FloatClass) : Option Int := float_shared% "floatOrder"
def floatTest (op : CmpOp) (ord : Option Int) : Bool := float_shared% "floatTest"
def compareFloat (op : CmpOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) : Int := float_shared% "compareFloat"

def commonFloatFormat (a b : BinaryFloatFormat) : BinaryFloatFormat := float_shared% "commonFloatFormat"
def compareFormatsAt (op : CmpOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) : Int :=
  float_shared% "compareFormatsAt"
def compareFormats (op : CmpOp) (a b : BinaryFloatFormat) (x y : FloatObservation) : Int :=
  float_shared% "compareFormats"
private abbrev payloadBit := Nat.testBit
private abbrev both := Bool.and
private abbrev xorSign := Bool.xor
private abbrev sameSign (x y : Bool) := x == y
private abbrev minZ := @min Int _
def quietBitNumber (fmt : BinaryFloatFormat) : Nat := float_shared% "quietBitNumber"
def hasQuietBit (fmt : BinaryFloatFormat) (p : Int) : Bool := float_shared% "hasQuietBit"
def quietClass (fmt : BinaryFloatFormat) (s : Bool) (p : Int) : FloatClass := float_shared% "quietClass"
def binaryNaN (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass := float_shared% "binaryNaN"
def alignedMantissa (s : Bool) (m e base : Int) : Int := float_shared% "alignedMantissa"
def normalizedSum (fmt : BinaryFloatFormat) (z e : Int) : FloatClass := float_shared% "normalizedSum"
def addFiniteAt (fmt : BinaryFloatFormat) (sx : Bool) (m e : Int) (sy : Bool) (n f base : Int) : FloatClass :=
  float_shared% "addFiniteAt"
def addClasses (fmt : BinaryFloatFormat) (nan x y : FloatClass) : FloatClass := float_shared% "addClasses"
def multiplyClasses (fmt : BinaryFloatFormat) (nan x y : FloatClass) : FloatClass := float_shared% "multiplyClasses"
open RingOp in
def ringClasses (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass := float_shared% "ringClasses"
def floatRing (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation := float_shared% "floatRing"

def floatRingAt (op : RingOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  float_shared% "floatRingAt"
def floatRingFormats (op : RingOp) (a b : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  float_shared% "floatRingFormats"
def quotientExponent (fmt : BinaryFloatFormat) (m e n f : Int) : Int := float_shared% "quotientExponent"
def stickyQuotient (q d : Int) : Int := float_shared% "stickyQuotient"
def chooseQuotient (q r n k : Int) : Int := float_shared% "chooseQuotient"
def quotientCarry (fmt : BinaryFloatFormat) (s : Bool) (q r n e k : Int) : FloatClass := float_shared% "quotientCarry"
def quotientRound (fmt : BinaryFloatFormat) (s : Bool) (q r n e : Int) : FloatClass := float_shared% "quotientRound"
def divideScaled (fmt : BinaryFloatFormat) (s : Bool) (num n base : Int) : FloatClass := float_shared% "divideScaled"
def divideFiniteAt (fmt : BinaryFloatFormat) (s : Bool) (m e n f base : Int) : FloatClass := float_shared% "divideFiniteAt"
def divideClasses (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass := float_shared% "divideClasses"
def floatQuotient (fmt : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation := float_shared% "floatQuotient"
def floatQuotientAt (a b dst : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation := float_shared% "floatQuotientAt"
def floatQuotientFormats (a b : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  float_shared% "floatQuotientFormats"
def truncateFloat (fmt : BinaryFloatFormat) (obs : FloatObservation) : Option Int := float_shared% "truncateFloat"
def castRegister (k : IntKind) : IntKind := float_shared% "castRegister"
def narrowTruncated (k : IntKind) (z : Int) : Option Int := float_shared% "narrowTruncated"
def floatToInt (fmt : BinaryFloatFormat) (k : IntKind) (obs : FloatObservation) : Option Int :=
  float_shared% "floatToInt"

theorem floatToInt_some {fmt k v n} : floatToInt fmt k v = some n ↔
    ∃ z, truncateFloat fmt v = some z ∧ InRange (castRegister k) z ∧ convertInt k z = n := by
  unfold floatToInt
  cases h : truncateFloat fmt v with
  | none => simp [Model.bind1]
  | some z =>
    simp only [Model.bind1, Option.some.injEq, exists_eq_left']
    unfold narrowTruncated
    cases c : checkInt (castRegister k) z with
    | none =>
      have no : ¬ InRange (castRegister k) z := fun r => by
        have := checkInt_some.mpr ⟨rfl, r⟩
        rw [c] at this
        contradiction
      simp [Model.bind1, no]
    | some u =>
      obtain ⟨rfl, r⟩ := checkInt_some.mp c
      simp [Model.bind1, r]
theorem floatToInt_exact {fmt k v z} (truncated : truncateFloat fmt v = some z) (fits : InRange k z) :
    floatToInt fmt k v = some z := by
  refine floatToInt_some.mpr ⟨z, truncated, ?_, convert_preserves fits⟩
  have lo : lowerBound (castRegister k) ≤ lowerBound k := by cases k <;> decide
  have hi : lowerBound k + span k ≤ lowerBound (castRegister k) + span (castRegister k) := by cases k <;> decide
  exact ⟨Int.le_trans lo fits.1, Int.lt_of_lt_of_le fits.2 hi⟩
end FloatModel

namespace ScalarModel
open IntKind BinaryFloatFormat List FloatObservation FloatUnaryOp IntTree UnaryIntOp BitOp DivOp
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev byteCode := Char.toNat
private abbrev fromLetters := String.mk
private abbrev letters := String.toList

inductive ScalarKind where | scalarInt (k : IntKind) | scalarFloat (fmt : BinaryFloatFormat)
inductive ScalarTree where
  | integerLeaf (a : IntTree) | floatingLeaf (a : FloatTree) | scalarCast (dst : ScalarKind) (a : ScalarTree)
  | scalarUnary (op : FloatUnaryOp) (a : ScalarTree)
  | scalarCompare (op : CmpOp) (l r : ScalarTree)
  | scalarRing (op : RingOp) (l r : ScalarTree)
  | scalarDivide (l r : ScalarTree)
inductive ScalarObservation where | integerResult (z : Int) | floatResult (v : FloatObservation)
open ScalarKind ScalarTree ScalarObservation

def unaryKind (op : FloatUnaryOp) (k : ScalarKind) : ScalarKind := float_shared% "unaryKind"
def ringKind (a b : ScalarKind) : ScalarKind := float_shared% "ringKind"
def scalarKind (t : ScalarTree) : ScalarKind := float_shared% "scalarKind"
def castObservation (src dst : ScalarKind) (v : ScalarObservation) : Option ScalarObservation :=
  float_shared% "castObservation"
def evalFloatUnary (op : FloatUnaryOp) (fmt : BinaryFloatFormat) (v : FloatObservation) : ScalarObservation :=
  float_shared% "evalFloatUnary"
def unaryObservation (op : FloatUnaryOp) (src : ScalarKind) (o : ScalarObservation) : Option ScalarObservation :=
  float_shared% "unaryObservation"
def compareObservation (op : CmpOp) (a b : ScalarKind) (x y : ScalarObservation) : Option ScalarObservation :=
  float_shared% "compareObservation"
def arithmeticObservation (value : BinaryFloatFormat → BinaryFloatFormat → FloatObservation → FloatObservation → FloatObservation)
    (a b : ScalarKind) (x y : ScalarObservation) : Option ScalarObservation := float_shared% "arithmeticObservation"
def ringObservation (op : RingOp) : ScalarKind → ScalarKind → ScalarObservation → ScalarObservation → Option ScalarObservation :=
  float_shared% "ringObservation"
def scalarMeaning (lookup : IntegerBindings) (t : ScalarTree) : Option ScalarObservation := float_shared% "scalarMeaning"
def scalarCastTag (c : Nat) : Option ScalarKind := float_shared% "scalarCastTag"
def addScalarCast (c : Nat) (a : ScalarTree) : Option ScalarTree := float_shared% "addScalarCast"
def addFloatUnary (op : FloatUnaryOp) (a : ScalarTree) : Option ScalarTree := float_shared% "addFloatUnary"
def addScalarOp (c : Nat) (a : ScalarTree) : Option ScalarTree := float_shared% "addScalarOp"
def addFloatBinary (node : ScalarTree → ScalarTree → ScalarTree) (l r : ScalarTree) : Option ScalarTree :=
  float_shared% "addFloatBinary"
def addFloatCompare (op : CmpOp) : ScalarTree → ScalarTree → Option ScalarTree := float_shared% "addFloatCompare"
private abbrev tagNumber := Int.toNat
def packetFloatLeaf (tag : Int) (a : IntTree) : Option ScalarTree := float_shared% "packetFloatLeaf"
def decodeScalarPacket (p : IntTree) : Option ScalarTree := float_shared% "decodeScalarPacket"
def decodeScalarChars (w : List Char) : Option ScalarTree := float_shared% "decodeScalarChars"
def decodeScalar (w : String) : Option ScalarTree := float_shared% "decodeScalar"
def scalarWordValue (lookup : IntegerBindings) (w : String) : Option ScalarObservation :=
  float_shared% "scalarWordValue"
end ScalarModel
end LeanC.Clight
