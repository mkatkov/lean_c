import LeanC.Clight.Shared
import LeanC.Clight.ScalarModel

/- The native scalar evaluator no longer imports Rocq sources. Until retirement
of the old exporter, recheck its shared equations in the legacy build. -/
namespace LeanC.Clight
open IntegerModel BinaryFloatFormat
open Model (zmod floorDiv bind1 bind2)

namespace FloatModel.LegacyExpr
open LeanC.Clight.FloatModel List IntKind FloatTree FloatObservation FloatClass CmpOp RingOp
private abbrev zsub (a b : Int) := a - b
private abbrev zadd (a b : Int) := a + b
private abbrev zmul (a b : Int) := a * b
private abbrev sameZ (a b : Int) := decide (a = b)
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev magnitudeLog (z : Int) : Int := z.natAbs.log2
private abbrev Some {α} := @Option.some α
private abbrev None {α} := @Option.none α
private abbrev letters := String.toList
private abbrev byteCode := Char.toNat
private abbrev fromLetters := String.ofList

example (fmt : BinaryFloatFormat) :
    floatPrecision fmt = (float_shared% "floatPrecision") := rfl
example (fmt : BinaryFloatFormat) (z : Int) :
    spacingExponent fmt z = (float_shared% "spacingExponent") := rfl
example (q r d : Int) :
    nearestQuotient q r d = (float_shared% "nearestQuotient") := rfl
example (z d : Int) :
    roundMultiple z d = (float_shared% "roundMultiple") := rfl
example (fmt : BinaryFloatFormat) (z : Int) :
    roundInteger fmt z = (float_shared% "roundInteger") := rfl
example (t : FloatTree) :
    floatKind t = (float_shared% "floatKind") := rfl
example (fmt : BinaryFloatFormat) (z : Int) :
    integerObservation fmt z = (float_shared% "integerObservation") := rfl
example (lookup : IntegerBindings) (t : FloatTree) :
    floatMeaning lookup t = (float_shared% "floatMeaning") := rfl
example (c : Nat) (t : IntTree) :
    readFloatNode c t = (float_shared% "readFloatNode") := rfl
example (w : String) :
    decodeFloat w = (float_shared% "decodeFloat") := rfl
example (lookup : IntegerBindings) (w : String) :
    floatWordValue lookup w = (float_shared% "floatWordValue") := rfl
end FloatModel.LegacyExpr

namespace FloatModel
open List IntKind FloatTree FloatObservation FloatClass CmpOp RingOp
private abbrev zadd (x y : Int) := x + y
private abbrev zsub (x y : Int) := x - y
private abbrev zmul (x y : Int) := x * y
private abbrev zneg (x : Int) := -x
private abbrev lessZ (x y : Int) := decide (x < y)
private abbrev leZ (x y : Int) := decide (x ≤ y)
private abbrev sameZ (x y : Int) := decide (x = y)
private abbrev zeroZ (x : Int) := decide (x = 0)
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev maxZ := @max Int _
private abbrev magnitudeLog (z : Int) : Int := z.natAbs.log2
private abbrev absZ (z : Int) : Int := z.natAbs
private abbrev toZ := Int.ofNat
private abbrev naturalBits := Int.toNat
private abbrev orBits := Nat.lor
private abbrev boolNot := Bool.not
private abbrev payloadBit := Nat.testBit
private abbrev both := Bool.and
private abbrev xorSign := Bool.xor
private abbrev sameSign (x y : Bool) := x == y
private abbrev minZ := @min Int _

example (fmt : BinaryFloatFormat) :
    fractionSpan fmt = (float_shared% "fractionSpan") := rfl
example (fmt : BinaryFloatFormat) :
    exponentSpan fmt = (float_shared% "exponentSpan") := rfl
example (fmt : BinaryFloatFormat) :
    leastExponent fmt = (float_shared% "leastExponent") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) :
    decodeFields fmt s m e = (float_shared% "decodeFields") := rfl
example (fmt : BinaryFloatFormat) (bits : Int) :
    decodeBits fmt bits = (float_shared% "decodeBits") := rfl
example (m : Int) :
    digitsOf m = (float_shared% "digitsOf") := rfl
example (fmt : BinaryFloatFormat) (m e : Int) :
    preferredExponent fmt m e = (float_shared% "preferredExponent") := rfl
example (fmt : BinaryFloatFormat) :
    topExponent fmt = (float_shared% "topExponent") := rfl
example (fmt : BinaryFloatFormat) (m e : Int) :
    dropCount fmt m e = (float_shared% "dropCount") := rfl
example (m d : Int) :
    roundedQuotient m d = (float_shared% "roundedQuotient") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) :
    fitDyadic fmt s m e = (float_shared% "fitDyadic") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e k : Int) :
    fitCarry fmt s m e k = (float_shared% "fitCarry") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (q e : Int) :
    normalizeCarry fmt s q e = (float_shared% "normalizeCarry") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e k : Int) :
    roundShift fmt s m e k = (float_shared% "roundShift") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) :
    roundAligned fmt s m e = (float_shared% "roundAligned") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e target : Int) :
    alignDyadic fmt s m e target = (float_shared% "alignDyadic") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) :
    normalizeDyadic fmt s m e = (float_shared% "normalizeDyadic") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (frac exp : Int) :
    fieldBits fmt s frac exp = (float_shared% "fieldBits") := rfl
example (fmt : BinaryFloatFormat) (c : FloatClass) :
    encodeClass fmt c = (float_shared% "encodeClass") := rfl
example (fmt : BinaryFloatFormat) (v : FloatObservation) :
    observationClass fmt v = (float_shared% "observationClass") := rfl
example (fmt : BinaryFloatFormat) (p : Int) :
    quietPayload fmt p = (float_shared% "quietPayload") := rfl
example (p : Int) :
    widenPayload p = (float_shared% "widenPayload") := rfl
example (p : Int) :
    narrowPayload p = (float_shared% "narrowPayload") := rfl
example (dst : BinaryFloatFormat) (p : Int) :
    convertPayload dst p = (float_shared% "convertPayload") := rfl
example (dst : BinaryFloatFormat) (c : FloatClass) :
    convertClass dst c = (float_shared% "convertClass") := rfl
example (src dst : BinaryFloatFormat) (v : FloatObservation) :
    crossFormat src dst v = (float_shared% "crossFormat") := rfl
example (src dst : BinaryFloatFormat) (v : FloatObservation) :
    changeFormat src dst v = (float_shared% "changeFormat") := rfl
example (m e : Int) :
    truncatedMagnitude m e = (float_shared% "truncatedMagnitude") := rfl
example (s : Bool) (m : Int) :
    signMagnitude s m = (float_shared% "signMagnitude") := rfl
example (c : FloatClass) :
    truncateClass c = (float_shared% "truncateClass") := rfl
example (c : FloatClass) :
    negClass c = (float_shared% "negClass") := rfl
example (fmt : BinaryFloatFormat) (v : FloatObservation) :
    negFloat fmt v = (float_shared% "negFloat") := rfl
example (c : FloatClass) :
    classIsZero c = (float_shared% "classIsZero") := rfl
example (fmt : BinaryFloatFormat) (v : FloatObservation) :
    notFloat fmt v = (float_shared% "notFloat") := rfl
example (op : CmpOp) :
    unorderedTest op = (float_shared% "unorderedTest") := rfl
example (c : FloatClass) :
    classRank c = (float_shared% "classRank") := rfl
example (x y : Int) :
    orderInt x y = (float_shared% "orderInt") := rfl
example (m e n f : Int) :
    orderMagnitude m e n f = (float_shared% "orderMagnitude") := rfl
example (x y : FloatClass) :
    floatOrder x y = (float_shared% "floatOrder") := rfl
example (op : CmpOp) (ord : Option Int) :
    floatTest op ord = (float_shared% "floatTest") := rfl
example (op : CmpOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) :
    compareFloat op fmt x y = (float_shared% "compareFloat") := rfl
example (a b : BinaryFloatFormat) :
    commonFloatFormat a b = (float_shared% "commonFloatFormat") := rfl
example (op : CmpOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) :
    compareFormatsAt op a b dst x y = (float_shared% "compareFormatsAt") := rfl
example (op : CmpOp) (a b : BinaryFloatFormat) (x y : FloatObservation) :
    compareFormats op a b x y = (float_shared% "compareFormats") := rfl
example (fmt : BinaryFloatFormat) :
    quietBitNumber fmt = (float_shared% "quietBitNumber") := rfl
example (fmt : BinaryFloatFormat) (p : Int) :
    hasQuietBit fmt p = (float_shared% "hasQuietBit") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (p : Int) :
    quietClass fmt s p = (float_shared% "quietClass") := rfl
-- Specialize the shared equations to the legacy target.
private abbrev binaryNaN := binaryNaNFor .aarch64
private abbrev ringClasses := ringClassesFor .aarch64
private abbrev floatRing := floatRingFor .aarch64
private abbrev floatRingAt := floatRingAtFor .aarch64
private abbrev floatRingFormats := floatRingFormatsFor .aarch64
private abbrev divideClasses := divideClassesFor .aarch64
private abbrev floatQuotient := floatQuotientFor .aarch64
private abbrev floatQuotientAt := floatQuotientAtFor .aarch64
private abbrev floatQuotientFormats := floatQuotientFormatsFor .aarch64

example (fmt : BinaryFloatFormat) (x y : FloatClass) :
    binaryNaN fmt x y = (float_shared% "binaryNaN") := rfl
example (s : Bool) (m e base : Int) :
    alignedMantissa s m e base = (float_shared% "alignedMantissa") := rfl
example (fmt : BinaryFloatFormat) (z e : Int) :
    normalizedSum fmt z e = (float_shared% "normalizedSum") := rfl
example (fmt : BinaryFloatFormat) (sx : Bool) (m e : Int) (sy : Bool) (n f base : Int) :
    addFiniteAt fmt sx m e sy n f base = (float_shared% "addFiniteAt") := rfl
example (fmt : BinaryFloatFormat) (nan x y : FloatClass) :
    addClasses fmt nan x y = (float_shared% "addClasses") := rfl
example (fmt : BinaryFloatFormat) (nan x y : FloatClass) :
    multiplyClasses fmt nan x y = (float_shared% "multiplyClasses") := rfl
example (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatClass) :
    ringClasses op fmt x y = (float_shared% "ringClasses") := rfl
example (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) :
    floatRing op fmt x y = (float_shared% "floatRing") := rfl
example (op : RingOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) :
    floatRingAt op a b dst x y = (float_shared% "floatRingAt") := rfl
example (op : RingOp) (a b : BinaryFloatFormat) (x y : FloatObservation) :
    floatRingFormats op a b x y = (float_shared% "floatRingFormats") := rfl
example (fmt : BinaryFloatFormat) (m e n f : Int) :
    quotientExponent fmt m e n f = (float_shared% "quotientExponent") := rfl
example (q d : Int) :
    stickyQuotient q d = (float_shared% "stickyQuotient") := rfl
example (q r n k : Int) :
    chooseQuotient q r n k = (float_shared% "chooseQuotient") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (q r n e k : Int) :
    quotientCarry fmt s q r n e k = (float_shared% "quotientCarry") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (q r n e : Int) :
    quotientRound fmt s q r n e = (float_shared% "quotientRound") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (num n base : Int) :
    divideScaled fmt s num n base = (float_shared% "divideScaled") := rfl
example (fmt : BinaryFloatFormat) (s : Bool) (m e n f base : Int) :
    divideFiniteAt fmt s m e n f base = (float_shared% "divideFiniteAt") := rfl
example (fmt : BinaryFloatFormat) (x y : FloatClass) :
    divideClasses fmt x y = (float_shared% "divideClasses") := rfl
example (fmt : BinaryFloatFormat) (x y : FloatObservation) :
    floatQuotient fmt x y = (float_shared% "floatQuotient") := rfl
example (a b dst : BinaryFloatFormat) (x y : FloatObservation) :
    floatQuotientAt a b dst x y = (float_shared% "floatQuotientAt") := rfl
example (a b : BinaryFloatFormat) (x y : FloatObservation) :
    floatQuotientFormats a b x y = (float_shared% "floatQuotientFormats") := rfl
example (fmt : BinaryFloatFormat) (obs : FloatObservation) :
    truncateFloat fmt obs = (float_shared% "truncateFloat") := rfl
example (k : IntKind) :
    castRegister k = (float_shared% "castRegister") := rfl
example (k : IntKind) (z : Int) :
    narrowTruncated k z = (float_shared% "narrowTruncated") := rfl
example (fmt : BinaryFloatFormat) (k : IntKind) (obs : FloatObservation) :
    floatToInt fmt k obs = (float_shared% "floatToInt") := rfl
end FloatModel

namespace ScalarModel
open FloatModel ScalarKind ScalarTree ScalarObservation IntKind List FloatObservation FloatUnaryOp IntTree UnaryIntOp BitOp DivOp
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev byteCode := Char.toNat
private abbrev fromLetters := String.ofList
private abbrev letters := String.toList
private abbrev tagNumber := Int.toNat

example (op : FloatUnaryOp) (k : ScalarKind) :
    unaryKind op k = (float_shared% "unaryKind") := rfl
example (a b : ScalarKind) :
    ringKind a b = (float_shared% "ringKind") := rfl
example (t : ScalarTree) :
    scalarKind t = (float_shared% "scalarKind") := by cases t <;> rfl
example (src dst : ScalarKind) (v : ScalarObservation) :
    castObservation src dst v = (float_shared% "castObservation") := rfl
example (op : FloatUnaryOp) (fmt : BinaryFloatFormat) (v : FloatObservation) :
    evalFloatUnary op fmt v = (float_shared% "evalFloatUnary") := rfl
example (op : FloatUnaryOp) (src : ScalarKind) (o : ScalarObservation) :
    unaryObservation op src o = (float_shared% "unaryObservation") := rfl
example (op : CmpOp) (a b : ScalarKind) (x y : ScalarObservation) :
    compareObservation op a b x y = (float_shared% "compareObservation") := rfl
example (value : BinaryFloatFormat → BinaryFloatFormat → FloatObservation → FloatObservation → FloatObservation)
    (a b : ScalarKind) (x y : ScalarObservation) :
    arithmeticObservation value a b x y = (float_shared% "arithmeticObservation") := rfl
private abbrev ringObservation := ringObservationFor .aarch64
private abbrev scalarMeaning := scalarMeaningFor .aarch64
private abbrev scalarWordValue := scalarWordValueFor .aarch64

example (op : RingOp) :
    ringObservation op = (float_shared% "ringObservation") := rfl
example (lookup : IntegerBindings) (t : ScalarTree) :
    scalarMeaning lookup t = (float_shared% "scalarMeaning") := by cases t <;> rfl
example (c : Nat) :
    scalarCastTag c = (float_shared% "scalarCastTag") := rfl
example (c : Nat) (a : ScalarTree) :
    addScalarCast c a = (float_shared% "addScalarCast") := rfl
example (op : FloatUnaryOp) (a : ScalarTree) :
    addFloatUnary op a = (float_shared% "addFloatUnary") := rfl
example (c : Nat) (a : ScalarTree) :
    addScalarOp c a = (float_shared% "addScalarOp") := rfl
example (node : ScalarTree → ScalarTree → ScalarTree) (l r : ScalarTree) :
    addFloatBinary node l r = (float_shared% "addFloatBinary") := rfl
example (op : CmpOp) :
    addFloatCompare op = (float_shared% "addFloatCompare") := rfl
example (tag : Int) (a : IntTree) :
    packetFloatLeaf tag a = (float_shared% "packetFloatLeaf") := rfl
example (p : IntTree) :
    decodeScalarPacket p = (float_shared% "decodeScalarPacket") := by
  cases p with
  | intUnary op | intDiv op => cases op <;> rfl
  | intBit op l =>
    cases op <;> cases l <;> try rfl
    all_goals rename_i k z; cases k <;> rfl
  | _ => rfl
example (w : List Char) :
    decodeScalarChars w = (float_shared% "decodeScalarChars") := by cases w <;> rfl
example (w : String) :
    decodeScalar w = (float_shared% "decodeScalar") := rfl
example (lookup : IntegerBindings) (w : String) :
    scalarWordValue lookup w = (float_shared% "scalarWordValue") := rfl
end ScalarModel

end LeanC.Clight
