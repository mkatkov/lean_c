import LeanC.Clight.FloatExpr
namespace LeanC.Clight
open IntegerModel FloatModel
open Model (bind1 bind2)

namespace FloatModel
open LeanC.Clight.Model (floorDiv zmod)
open BinaryFloatFormat IntKind FloatObservation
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

inductive FloatClass where
  | ieeeZero (negative : Bool)
  | ieeeFinite (negative : Bool) (mantissa exponent : Int)
  | ieeeInfinity (negative : Bool)
  | ieeeNaN (negative : Bool) (payload : Int)
  deriving DecidableEq
open FloatClass

def fractionSpan (fmt : BinaryFloatFormat) : Int :=
  match fmt with | binary32 => 8388608 | binary64 => 4503599627370496
def exponentSpan (fmt : BinaryFloatFormat) : Int :=
  match fmt with | binary32 => 256 | binary64 => 2048
def leastExponent (fmt : BinaryFloatFormat) : Int :=
  match fmt with | binary32 => zneg 149 | binary64 => zneg 1074
def decodeFields (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass :=
  if zeroZ e then
    if zeroZ m then ieeeZero s else ieeeFinite s m (leastExponent fmt)
  else if sameZ e (zsub (exponentSpan fmt) 1) then
    if zeroZ m then ieeeInfinity s else ieeeNaN s m
  else ieeeFinite s (zadd m (fractionSpan fmt)) (zsub (zadd e (leastExponent fmt)) 1)
def decodeBits (fmt : BinaryFloatFormat) (bits : Int) : FloatClass :=
  decodeFields fmt (leZ (zmul (fractionSpan fmt) (exponentSpan fmt)) bits)
    (zmod bits (fractionSpan fmt)) (zmod (floorDiv bits (fractionSpan fmt)) (exponentSpan fmt))
private abbrev maxZ := @max Int _
private abbrev magnitudeLog (z : Int) : Int := z.natAbs.log2
private abbrev absZ (z : Int) : Int := z.natAbs
private abbrev toZ := Int.ofNat
private abbrev naturalBits := Int.toNat
private abbrev orBits := Nat.lor

def digitsOf (m : Int) : Int :=
  if zeroZ m then 0 else zadd (magnitudeLog m) 1
def preferredExponent (fmt : BinaryFloatFormat) (m e : Int) : Int :=
  maxZ (zsub (zadd (digitsOf m) e) (floatPrecision fmt)) (leastExponent fmt)
def topExponent (fmt : BinaryFloatFormat) : Int :=
  match fmt with | binary32 => 104 | binary64 => 971
def dropCount (fmt : BinaryFloatFormat) (m e : Int) : Int :=
  maxZ 0 (zsub (preferredExponent fmt m e) e)
def roundedQuotient (m d : Int) : Int :=
  nearestQuotient (floorDiv m d) (zmod m d) d
def fitDyadic (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass :=
  if zeroZ m then ieeeZero s else if leZ e (topExponent fmt) then ieeeFinite s m e else ieeeInfinity s
def fitCarry (fmt : BinaryFloatFormat) (s : Bool) (m e k : Int) : FloatClass :=
  fitDyadic fmt s (floorDiv m (shiftScale k)) (zadd e k)
def normalizeCarry (fmt : BinaryFloatFormat) (s : Bool) (q e : Int) : FloatClass :=
  fitCarry fmt s q e (dropCount fmt q e)
def roundShift (fmt : BinaryFloatFormat) (s : Bool) (m e k : Int) : FloatClass :=
  normalizeCarry fmt s (roundedQuotient m (shiftScale k)) (zadd e k)
def roundAligned (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass :=
  roundShift fmt s m e (dropCount fmt m e)
def alignDyadic (fmt : BinaryFloatFormat) (s : Bool) (m e target : Int) : FloatClass :=
  if lessZ target e then roundAligned fmt s (zmul m (shiftScale (zsub e target))) target
  else roundAligned fmt s m e
def normalizeDyadic (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) : FloatClass :=
  if zeroZ m then ieeeZero s else alignDyadic fmt s m e (preferredExponent fmt m e)
def fieldBits (fmt : BinaryFloatFormat) (s : Bool) (frac exp : Int) : Int :=
  zadd (zmul (zadd (if s then exponentSpan fmt else 0) exp) (fractionSpan fmt)) frac
def encodeClass (fmt : BinaryFloatFormat) (c : FloatClass) : Int :=
  match c with
  | ieeeZero s => fieldBits fmt s 0 0
  | ieeeInfinity s => fieldBits fmt s 0 (zsub (exponentSpan fmt) 1)
  | ieeeNaN s p => fieldBits fmt s p (zsub (exponentSpan fmt) 1)
  | ieeeFinite s m e => if lessZ m (fractionSpan fmt) then fieldBits fmt s m 0
    else fieldBits fmt s (zsub m (fractionSpan fmt)) (zadd (zsub e (leastExponent fmt)) 1)
def observationClass (fmt : BinaryFloatFormat) (v : FloatObservation) : FloatClass :=
  match v with
  | bitPattern bits => decodeBits fmt bits
  | roundedValue z s => if zeroZ z then ieeeZero s else normalizeDyadic fmt (lessZ z 0) (absZ z) 0
def quietPayload (fmt : BinaryFloatFormat) (p : Int) : Int :=
  maxZ 1 (zmod (toZ (orBits (naturalBits p) (naturalBits (floorDiv (fractionSpan fmt) 2)))) (fractionSpan fmt))
def widenPayload (p : Int) : Int :=
  quietPayload binary64 (zmul p 536870912)
def narrowPayload (p : Int) : Int :=
  quietPayload binary32 (maxZ 1 (floorDiv (quietPayload binary64 p) 536870912))
def convertPayload (dst : BinaryFloatFormat) (p : Int) : Int :=
  match dst with | binary32 => narrowPayload p | binary64 => widenPayload p
def convertClass (dst : BinaryFloatFormat) (c : FloatClass) : FloatClass :=
  match c with
  | ieeeZero s => ieeeZero s | ieeeInfinity s => ieeeInfinity s
  | ieeeFinite s m e => normalizeDyadic dst s m e
  | ieeeNaN s p => ieeeNaN s (convertPayload dst p)
def crossFormat (src dst : BinaryFloatFormat) (v : FloatObservation) : FloatObservation :=
  bitPattern (encodeClass dst (convertClass dst (observationClass src v)))
def changeFormat (src dst : BinaryFloatFormat) (v : FloatObservation) : FloatObservation :=
  match src, dst with
  | binary32, binary64 => crossFormat src dst v | binary64, binary32 => crossFormat src dst v
  | _, _ => v

def truncatedMagnitude (m e : Int) : Int :=
  if lessZ e 0 then floorDiv m (shiftScale (zneg e)) else zmul m (shiftScale e)
def signMagnitude (s : Bool) (m : Int) : Int :=
  if s then zneg m else m
def truncateClass (c : FloatClass) : Option Int :=
  match c with
  | ieeeZero _ => Some 0
  | ieeeFinite s m e => Some (signMagnitude s (truncatedMagnitude m e))
  | _ => None
inductive FloatUnaryOp where | floatNeg | floatNot
private abbrev boolNot := Bool.not
def negClass (c : FloatClass) : FloatClass :=
  match c with
  | ieeeZero s => ieeeZero (boolNot s) | ieeeInfinity s => ieeeInfinity (boolNot s)
  | ieeeFinite s m e => ieeeFinite (boolNot s) m e | ieeeNaN s p => ieeeNaN (boolNot s) p
def negFloat (fmt : BinaryFloatFormat) (v : FloatObservation) : FloatObservation :=
  bitPattern (encodeClass fmt (negClass (observationClass fmt v)))
def classIsZero (c : FloatClass) : Bool :=
  match c with | ieeeZero _ => true | _ => false
def notFloat (fmt : BinaryFloatFormat) (v : FloatObservation) : Int :=
  truthInt (classIsZero (observationClass fmt v))

open CmpOp in
def unorderedTest (op : CmpOp) : Bool :=
  match op with | differentFrom => true | _ => false
def classRank (c : FloatClass) : Int :=
  match c with
  | ieeeInfinity s => if s then 0 else 4
  | ieeeFinite s _ _ => if s then 1 else 3
  | _ => 2
def orderInt (x y : Int) : Int :=
  if sameZ x y then 0 else if lessZ x y then zneg 1 else 1
def orderMagnitude (m e n f : Int) : Int :=
  if sameZ e f then orderInt m n else orderInt e f
def floatOrder (x y : FloatClass) : Option Int :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ => None
  | ieeeFinite sx m e, ieeeFinite sy n f =>
      if sameZ (classRank x) (classRank y) then Some (signMagnitude sx (orderMagnitude m e n f))
      else Some (orderInt (classRank x) (classRank y))
  | _, _ => Some (orderInt (classRank x) (classRank y))
def floatTest (op : CmpOp) (ord : Option Int) : Bool :=
  match ord with
  | Some z => compareValues op z 0
  | None => unorderedTest op
def compareFloat (op : CmpOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) : Int :=
  truthInt (floatTest op (floatOrder (observationClass fmt x) (observationClass fmt y)))

def commonFloatFormat (a b : BinaryFloatFormat) : BinaryFloatFormat :=
  match a, b with | binary32, binary32 => binary32 | _, _ => binary64
def compareFormatsAt (op : CmpOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) : Int :=
  compareFloat op dst (changeFormat a dst x) (changeFormat b dst y)
def compareFormats (op : CmpOp) (a b : BinaryFloatFormat) (x y : FloatObservation) : Int :=
  compareFormatsAt op a b (commonFloatFormat a b) x y
private abbrev payloadBit := Nat.testBit
private abbrev both := Bool.and
private abbrev xorSign := Bool.xor
private abbrev sameSign (x y : Bool) := x == y
private abbrev minZ := @min Int _
def quietBitNumber (fmt : BinaryFloatFormat) : Nat :=
  match fmt with | binary32 => 22 | binary64 => 51
def hasQuietBit (fmt : BinaryFloatFormat) (p : Int) : Bool :=
  payloadBit (naturalBits p) (quietBitNumber fmt)
def quietClass (fmt : BinaryFloatFormat) (s : Bool) (p : Int) : FloatClass :=
  ieeeNaN s (quietPayload fmt p)
/-- CompCert chooses the NaN result of a binary operation per architecture.
The two targets share the finite arithmetic and rounding rules. -/
inductive FloatTarget where
  | x86_64
  | aarch64

private def armNaN (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass :=
  match x, y with
  | ieeeNaN sx px, ieeeNaN sy py =>
      if both (hasQuietBit fmt px) (boolNot (hasQuietBit fmt py))
      then quietClass fmt sy py else quietClass fmt sx px
  | ieeeNaN s p, _ | _, ieeeNaN s p => quietClass fmt s p
  | _, _ => ieeeNaN false (floorDiv (fractionSpan fmt) 2)
def binaryNaNFor (target : FloatTarget) (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass :=
  match target with
  | .aarch64 => armNaN fmt x y
  | .x86_64 =>
    match x, y with
    | ieeeNaN s p, _ => quietClass fmt s p
    | _, ieeeNaN s p => quietClass fmt s p
    | _, _ => ieeeNaN true (floorDiv (fractionSpan fmt) 2)

def alignedMantissa (s : Bool) (m e base : Int) : Int :=
  signMagnitude s (zmul m (shiftScale (zsub e base)))
def normalizedSum (fmt : BinaryFloatFormat) (z e : Int) : FloatClass :=
  normalizeDyadic fmt (lessZ z 0) (absZ z) e
def addFiniteAt (fmt : BinaryFloatFormat) (sx : Bool) (m e : Int) (sy : Bool) (n f base : Int) : FloatClass :=
  normalizedSum fmt (zadd (alignedMantissa sx m e base) (alignedMantissa sy n f base)) base
def addClasses (fmt : BinaryFloatFormat) (nan x y : FloatClass) : FloatClass :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ => nan
  | ieeeInfinity sx, ieeeInfinity sy => if sameSign sx sy then x else nan
  | ieeeInfinity _, _ => x | _, ieeeInfinity _ => y
  | ieeeZero sx, ieeeZero sy => ieeeZero (both sx sy)
  | ieeeZero _, _ => y | _, ieeeZero _ => x
  | ieeeFinite sx m e, ieeeFinite sy n f => addFiniteAt fmt sx m e sy n f (minZ e f)
def multiplyClasses (fmt : BinaryFloatFormat) (nan x y : FloatClass) : FloatClass :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ | ieeeInfinity _, ieeeZero _ | ieeeZero _, ieeeInfinity _ => nan
  | ieeeInfinity sx, ieeeInfinity sy | ieeeInfinity sx, ieeeFinite sy _ _ | ieeeFinite sx _ _, ieeeInfinity sy =>
      ieeeInfinity (xorSign sx sy)
  | ieeeZero sx, ieeeZero sy | ieeeZero sx, ieeeFinite sy _ _ | ieeeFinite sx _ _, ieeeZero sy =>
      ieeeZero (xorSign sx sy)
  | ieeeFinite sx m e, ieeeFinite sy n f => roundAligned fmt (xorSign sx sy) (zmul m n) (zadd e f)
open RingOp in
def ringClassesFor (target : FloatTarget) (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass :=
  match op with
  | sumOp => addClasses fmt (binaryNaNFor target fmt x y) x y
  | differenceOp => addClasses fmt (binaryNaNFor target fmt x y) x (negClass y)
  | productOp => multiplyClasses fmt (binaryNaNFor target fmt x y) x y
def floatRingFor (target : FloatTarget) (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  bitPattern (encodeClass fmt (ringClassesFor target op fmt (observationClass fmt x) (observationClass fmt y)))

def floatRingAtFor (target : FloatTarget) (op : RingOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  floatRingFor target op dst (changeFormat a dst x) (changeFormat b dst y)
def floatRingFormatsFor (target : FloatTarget) (op : RingOp) (a b : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  floatRingAtFor target op a b (commonFloatFormat a b) x y
def quotientExponent (fmt : BinaryFloatFormat) (m e n f : Int) : Int :=
  minZ (maxZ (zsub (zsub (zadd (digitsOf m) e) (zadd (digitsOf n) f)) (floatPrecision fmt)) (leastExponent fmt))
       (zsub e f)
def stickyQuotient (q d : Int) : Int :=
  if lessZ (zmul 2 (zmod q d)) d then floorDiv q d else zadd (floorDiv q d) 1
def chooseQuotient (q r n k : Int) : Int :=
  if zeroZ k then nearestQuotient q r n else
  if zeroZ r then roundedQuotient q (shiftScale k) else stickyQuotient q (shiftScale k)
def quotientCarry (fmt : BinaryFloatFormat) (s : Bool) (q r n e k : Int) : FloatClass :=
  normalizeCarry fmt s (chooseQuotient q r n k) (zadd e k)
def quotientRound (fmt : BinaryFloatFormat) (s : Bool) (q r n e : Int) : FloatClass :=
  quotientCarry fmt s q r n e (dropCount fmt q e)
def divideScaled (fmt : BinaryFloatFormat) (s : Bool) (num n base : Int) : FloatClass :=
  quotientRound fmt s (floorDiv num n) (zmod num n) n base
def divideFiniteAt (fmt : BinaryFloatFormat) (s : Bool) (m e n f base : Int) : FloatClass :=
  divideScaled fmt s (zmul m (shiftScale (zsub (zsub e f) base))) n base
def divideClassesFor (target : FloatTarget) (fmt : BinaryFloatFormat) (x y : FloatClass) : FloatClass :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ | ieeeInfinity _, ieeeInfinity _ | ieeeZero _, ieeeZero _ => binaryNaNFor target fmt x y
  | ieeeInfinity sx, ieeeFinite sy _ _ | ieeeInfinity sx, ieeeZero sy | ieeeFinite sx _ _, ieeeZero sy =>
      ieeeInfinity (xorSign sx sy)
  | ieeeFinite sx _ _, ieeeInfinity sy | ieeeZero sx, ieeeInfinity sy | ieeeZero sx, ieeeFinite sy _ _ =>
      ieeeZero (xorSign sx sy)
  | ieeeFinite sx m e, ieeeFinite sy n f =>
      divideFiniteAt fmt (xorSign sx sy) m e n f (quotientExponent fmt m e n f)
def floatQuotientFor (target : FloatTarget) (fmt : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  bitPattern (encodeClass fmt (divideClassesFor target fmt (observationClass fmt x) (observationClass fmt y)))
def floatQuotientAtFor (target : FloatTarget) (a b dst : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  floatQuotientFor target dst (changeFormat a dst x) (changeFormat b dst y)
def floatQuotientFormatsFor (target : FloatTarget) (a b : BinaryFloatFormat) (x y : FloatObservation) : FloatObservation :=
  floatQuotientAtFor target a b (commonFloatFormat a b) x y
def truncateFloat (fmt : BinaryFloatFormat) (obs : FloatObservation) : Option Int :=
  match obs with
  | bitPattern bits => truncateClass (decodeBits fmt bits)
  | roundedValue z _ => Some z
def castRegister (k : IntKind) : IntKind :=
  match k with | s8 => s32 | s16 => s32 | u8 => u32 | u16 => u32 | _ => k
def narrowTruncated (k : IntKind) (z : Int) : Option Int :=
  bind1 (fun n => Some (convertInt k n)) (checkInt (castRegister k) z)
def floatToInt (fmt : BinaryFloatFormat) (k : IntKind) (obs : FloatObservation) : Option Int :=
  bind1 (narrowTruncated k) (truncateFloat fmt obs)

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
private abbrev fromLetters := String.ofList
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

def unaryKind (op : FloatUnaryOp) (k : ScalarKind) : ScalarKind :=
  match op with | floatNeg => k | floatNot => scalarInt s32
def ringKind (a b : ScalarKind) : ScalarKind :=
  match a, b with
  | scalarFloat f, scalarFloat g => scalarFloat (commonFloatFormat f g)
  | _, _ => scalarInt s32
def scalarKind (t : ScalarTree) : ScalarKind :=
  match t with
  | integerLeaf a => scalarInt (integerKind a)
  | floatingLeaf a => scalarFloat (floatKind a)
  | scalarCompare _ _ _ => scalarInt s32
  | scalarRing _ l r | scalarDivide l r => ringKind (scalarKind l) (scalarKind r)
  | scalarCast dst _ => dst | scalarUnary op a => unaryKind op (scalarKind a)
def castObservation (src dst : ScalarKind) (v : ScalarObservation) : Option ScalarObservation :=
  match src, dst, v with
  | scalarFloat srcFmt, scalarFloat dstFmt, floatResult obs => Some (floatResult (changeFormat srcFmt dstFmt obs))
  | scalarFloat fmt, scalarInt k, floatResult obs => bind1 (fun z => Some (integerResult z)) (floatToInt fmt k obs)
  | scalarInt _, scalarFloat fmt, integerResult z => Some (floatResult (integerObservation fmt z))
  | scalarInt _, scalarInt k, integerResult z => Some (integerResult (convertInt k z))
  | _, _, _ => None
def evalFloatUnary (op : FloatUnaryOp) (fmt : BinaryFloatFormat) (v : FloatObservation) : ScalarObservation :=
  match op with | floatNeg => floatResult (negFloat fmt v) | floatNot => integerResult (notFloat fmt v)
def unaryObservation (op : FloatUnaryOp) (src : ScalarKind) (o : ScalarObservation) : Option ScalarObservation :=
  match src, o with
  | scalarFloat fmt, floatResult v => Some (evalFloatUnary op fmt v)
  | _, _ => None
def compareObservation (op : CmpOp) (a b : ScalarKind) (x y : ScalarObservation) : Option ScalarObservation :=
  match a, b, x, y with
  | scalarFloat f, scalarFloat g, floatResult ox, floatResult oy => Some (integerResult (compareFormats op f g ox oy))
  | _, _, _, _ => None
def arithmeticObservation (value : BinaryFloatFormat → BinaryFloatFormat → FloatObservation → FloatObservation → FloatObservation)
    (a b : ScalarKind) (x y : ScalarObservation) : Option ScalarObservation :=
  match a, b, x, y with
  | scalarFloat f, scalarFloat g, floatResult ox, floatResult oy => Some (floatResult (value f g ox oy))
  | _, _, _, _ => None
def ringObservationFor (target : FloatTarget) (op : RingOp) : ScalarKind → ScalarKind → ScalarObservation → ScalarObservation → Option ScalarObservation :=
  arithmeticObservation (floatRingFormatsFor target op)
def scalarMeaningFor (target : FloatTarget) (lookup : IntegerBindings) (t : ScalarTree) : Option ScalarObservation :=
  match t with
  | integerLeaf a => bind1 (fun z => Some (integerResult z)) (intMeaning lookup a)
  | floatingLeaf a => bind1 (fun v => Some (floatResult v)) (floatMeaning lookup a)
  | scalarDivide l r => bind2 (arithmeticObservation (floatQuotientFormatsFor target) (scalarKind l) (scalarKind r))
                             (scalarMeaningFor target lookup l) (scalarMeaningFor target lookup r)
  | scalarRing op l r => bind2 (ringObservationFor target op (scalarKind l) (scalarKind r))
                               (scalarMeaningFor target lookup l) (scalarMeaningFor target lookup r)
  | scalarCompare op l r => bind2 (compareObservation op (scalarKind l) (scalarKind r))
                                  (scalarMeaningFor target lookup l) (scalarMeaningFor target lookup r)
  | scalarUnary op a => bind1 (unaryObservation op (scalarKind a)) (scalarMeaningFor target lookup a)
  | scalarCast dst a => bind1 (castObservation (scalarKind a) dst) (scalarMeaningFor target lookup a)
def scalarCastTag (c : Nat) : Option ScalarKind :=
  match c with
  | 48 => Some (scalarInt s8) | 49 => Some (scalarInt u8)
  | 50 => Some (scalarInt s16) | 51 => Some (scalarInt u16)
  | 52 => Some (scalarInt s32) | 53 => Some (scalarInt u32)
  | 54 => Some (scalarInt s64) | 55 => Some (scalarInt u64)
  | 83 => Some (scalarFloat binary32) | 68 => Some (scalarFloat binary64)
  | _ => None
def addScalarCast (c : Nat) (a : ScalarTree) : Option ScalarTree :=
  match scalarCastTag c with
  | Some dst => Some (scalarCast dst a)
  | None => None
def addFloatUnary (op : FloatUnaryOp) (a : ScalarTree) : Option ScalarTree :=
  match scalarKind a with | scalarFloat _ => Some (scalarUnary op a) | _ => None
def addScalarOp (c : Nat) (a : ScalarTree) : Option ScalarTree :=
  if sameN c 78 then addFloatUnary floatNeg a else
  if sameN c 33 then addFloatUnary floatNot a else addScalarCast c a
def addFloatBinary (node : ScalarTree → ScalarTree → ScalarTree) (l r : ScalarTree) : Option ScalarTree :=
  match scalarKind l, scalarKind r with
  | scalarFloat _, scalarFloat _ => Some (node l r) | _, _ => None
def addFloatCompare (op : CmpOp) : ScalarTree → ScalarTree → Option ScalarTree :=
  addFloatBinary (scalarCompare op)
private abbrev tagNumber := Int.toNat
def packetFloatLeaf (tag : Int) (a : IntTree) : Option ScalarTree :=
  bind1 (fun f => Some (floatingLeaf f)) (readFloatNode (tagNumber tag) a)
def decodeScalarPacket (p : IntTree) : Option ScalarTree :=
  match p with
  | intUnary opposite a => Some (integerLeaf a)
  | intBit bitAnd (intLit u8 tag) a => packetFloatLeaf tag a
  | intBit bitOr (intLit u8 tag) a => bind1 (addScalarOp (tagNumber tag)) (decodeScalarPacket a)
  | intDiv quotient l r => bind2 (addFloatBinary scalarDivide) (decodeScalarPacket l) (decodeScalarPacket r)
  | intRing op l r => bind2 (addFloatBinary (scalarRing op)) (decodeScalarPacket l) (decodeScalarPacket r)
  | intCompare op l r => bind2 (addFloatCompare op) (decodeScalarPacket l) (decodeScalarPacket r)
  | _ => None
def decodeScalarChars (w : List Char) : Option ScalarTree :=
  match w with
  | nil => None
  | c :: rest =>
    if sameN (byteCode c) 73 then bind1 (fun a => Some (integerLeaf a)) (decodeInt (fromLetters rest)) else
    if sameN (byteCode c) 70 then bind1 (fun a => Some (floatingLeaf a)) (decodeFloat (fromLetters rest)) else
    if sameN (byteCode c) 66 then bind1 decodeScalarPacket (decodeInt (fromLetters rest)) else
    bind1 (addScalarOp (byteCode c)) (decodeScalarChars rest)
def decodeScalar (w : String) : Option ScalarTree :=
  decodeScalarChars (letters w)
def scalarWordValueFor (target : FloatTarget) (lookup : IntegerBindings) (w : String) : Option ScalarObservation :=
  bind1 (scalarMeaningFor target lookup) (decodeScalar w)
end ScalarModel
end LeanC.Clight
