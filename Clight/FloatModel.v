From Stdlib Require Import ZArith String Ascii List.
From LeanCProof Require Import I32Model IntegerModel.

Inductive BinaryFloatFormat := binary32 | binary64.
Definition floatBitsKind (fmt : BinaryFloatFormat) :=
  match fmt with | binary32 => u32 | binary64 => u64 end.

(* A literal's input word carries an unsigned tag and the complete IEEE bit
   pattern. Reject integer computations, mismatched tags and excess bits. *)
Definition readFloatBits (fmt : BinaryFloatFormat) (t : IntTree) : option Z :=
  match t with
  | intLit k z => if sameN (kindNumber k) (kindNumber (floatBitsKind fmt)) then checkInt k z else None
  | _ => None end.
Definition floatLiteralBits (fmt : BinaryFloatFormat) (w : string) :=
  bind1 (readFloatBits fmt) (decodeInt w).

(* Integer conversion rounds a signed mathematical value to the nearest
   multiple of the spacing at its magnitude. At a tie, the quotient is even. *)
Definition floatPrecision (fmt : BinaryFloatFormat) : Z :=
  match fmt with | binary32 => 24 | binary64 => 53 end.
Definition magnitudeLog (z : Z) := Z.log2 (Z.abs z).
Definition spacingExponent (fmt : BinaryFloatFormat) (z : Z) :=
  zsub (zadd (magnitudeLog z) 1) (floatPrecision fmt).
Definition nearestQuotient (q r d : Z) :=
  if lessZ (zadd r r) d then q else
  if lessZ d (zadd r r) then zadd q 1 else
  if sameZ (zmod q 2) 0 then q else zadd q 1.
Definition roundMultiple (z d : Z) :=
  zmul (nearestQuotient (floorDiv z d) (zmod z d) d) d.
Definition roundInteger (fmt : BinaryFloatFormat) (z : Z) :=
  if leZ (spacingExponent fmt z) 0 then z else
  roundMultiple z (shiftScale (spacingExponent fmt z)).

Inductive FloatTree :=
  | floatBitsNode (fmt : BinaryFloatFormat) (bits : Z)
  | floatIntNode (fmt : BinaryFloatFormat) (operand : IntTree).
Inductive FloatObservation :=
  | bitPattern (bits : Z)
  | roundedValue (integer : Z) (negative : bool).

Definition floatKind (t : FloatTree) :=
  match t with | floatBitsNode fmt _ => fmt | floatIntNode fmt _ => fmt end.
Definition integerObservation (fmt : BinaryFloatFormat) (z : Z) :=
  roundedValue (roundInteger fmt z) (lessZ z 0).
Definition floatMeaning (lookup : N -> option (IntKind * Z)) (t : FloatTree) :=
  match t with
  | floatBitsNode fmt z => bind1 (fun u => Some (bitPattern u)) (checkInt (floatBitsKind fmt) z)
  | floatIntNode fmt t => bind1 (fun u => Some (integerObservation fmt u)) (intMeaning lookup t)
  end.

Local Open Scope N_scope.
Definition readFloatNode (c : N) (t : IntTree) : option FloatTree :=
  match c with
  | 102 => bind1 (fun z => Some (floatBitsNode binary32 z)) (readFloatBits binary32 t)
  | 100 => bind1 (fun z => Some (floatBitsNode binary64 z)) (readFloatBits binary64 t)
  | 70 => Some (floatIntNode binary32 t)
  | 68 => Some (floatIntNode binary64 t)
  | _ => None end.
Definition fromLetters := string_of_list_ascii.
Definition decodeFloat (w : string) :=
  match letters w with
  | c :: rest => bind1 (readFloatNode (byteCode c)) (decodeInt (fromLetters rest))
  | nil => None end.
Definition floatWordValue (lookup : N -> option (IntKind * Z)) (w : string) :=
  bind1 (floatMeaning lookup) (decodeFloat w).

Local Open Scope Z_scope.
(* Decompose every IEEE payload without using host floating arithmetic. The
   finite case is the exact dyadic (-1)^sign * mantissa * 2^exponent. *)
Inductive FloatClass :=
  | ieeeZero (negative : bool)
  | ieeeFinite (negative : bool) (mantissa exponent : Z)
  | ieeeInfinity (negative : bool)
  | ieeeNaN (negative : bool) (payload : Z).
Definition fractionSpan (fmt : BinaryFloatFormat) : Z :=
  match fmt with | binary32 => 8388608 | binary64 => 4503599627370496 end.
Definition exponentSpan (fmt : BinaryFloatFormat) : Z :=
  match fmt with | binary32 => 256 | binary64 => 2048 end.
Definition leastExponent (fmt : BinaryFloatFormat) :=
  match fmt with | binary32 => zneg 149 | binary64 => zneg 1074 end.
Definition decodeFields (fmt : BinaryFloatFormat) (s : bool) (m e : Z) :=
  if zeroZ e then
    if zeroZ m then ieeeZero s else ieeeFinite s m (leastExponent fmt)
  else if sameZ e (zsub (exponentSpan fmt) 1) then
    if zeroZ m then ieeeInfinity s else ieeeNaN s m
  else ieeeFinite s (zadd m (fractionSpan fmt)) (zsub (zadd e (leastExponent fmt)) 1).
Definition decodeBits (fmt : BinaryFloatFormat) (bits : Z) :=
  decodeFields fmt (leZ (zmul (fractionSpan fmt) (exponentSpan fmt)) bits)
    (zmod bits (fractionSpan fmt)) (zmod (floorDiv bits (fractionSpan fmt)) (exponentSpan fmt)).

Definition truncatedMagnitude (m e : Z) :=
  if lessZ e 0 then floorDiv m (shiftScale (zneg e)) else zmul m (shiftScale e).
Definition signMagnitude (s : bool) (m : Z) := if s then zneg m else m.
Definition truncateClass (c : FloatClass) :=
  match c with
  | ieeeZero _ => Some 0
  | ieeeFinite s m e => Some (signMagnitude s (truncatedMagnitude m e))
  | _ => None end.
Definition truncateFloat (fmt : BinaryFloatFormat) (obs : FloatObservation) :=
  match obs with
  | bitPattern bits => truncateClass (decodeBits fmt bits)
  | roundedValue z _ => Some z end.

(* CompCert performs 8- and 16-bit casts through the signed or unsigned
   32-bit register selected by the destination declaration. *)
Definition castRegister (k : IntKind) :=
  match k with | s8 => s32 | s16 => s32 | u8 => u32 | u16 => u32 | _ => k end.
Definition narrowTruncated (k : IntKind) (z : Z) :=
  bind1 (fun n => Some (convertInt k n)) (checkInt (castRegister k) z).
Definition floatToInt (fmt : BinaryFloatFormat) (k : IntKind) (obs : FloatObservation) :=
  bind1 (narrowTruncated k) (truncateFloat fmt obs).

(* Normalize a positive dyadic at the destination precision. Left alignment
   supplies precision for an exact widening. Right shifts use a quotient,
   remainder and an even tie. A carry can move the rounded value up one binade. *)
Definition maxZ := Z.max.
Definition digitsOf (m : Z) := if zeroZ m then 0 else zadd (magnitudeLog m) 1.
Definition preferredExponent (fmt : BinaryFloatFormat) (m e : Z) :=
  maxZ (zsub (zadd (digitsOf m) e) (floatPrecision fmt)) (leastExponent fmt).
Definition topExponent (fmt : BinaryFloatFormat) : Z :=
  match fmt with | binary32 => 104 | binary64 => 971 end.
Definition dropCount (fmt : BinaryFloatFormat) (m e : Z) :=
  maxZ 0 (zsub (preferredExponent fmt m e) e).
Definition roundedQuotient (m d : Z) := nearestQuotient (floorDiv m d) (zmod m d) d.
Definition fitDyadic (fmt : BinaryFloatFormat) (s : bool) (m e : Z) :=
  if zeroZ m then ieeeZero s else if leZ e (topExponent fmt) then ieeeFinite s m e else ieeeInfinity s.
Definition fitCarry (fmt : BinaryFloatFormat) (s : bool) (m e k : Z) :=
  fitDyadic fmt s (floorDiv m (shiftScale k)) (zadd e k).
Definition normalizeCarry (fmt : BinaryFloatFormat) (s : bool) (q e : Z) :=
  fitCarry fmt s q e (dropCount fmt q e).
Definition roundShift (fmt : BinaryFloatFormat) (s : bool) (m e k : Z) :=
  normalizeCarry fmt s (roundedQuotient m (shiftScale k)) (zadd e k).
Definition roundAligned (fmt : BinaryFloatFormat) (s : bool) (m e : Z) :=
  roundShift fmt s m e (dropCount fmt m e).
Definition alignDyadic (fmt : BinaryFloatFormat) (s : bool) (m e target : Z) :=
  if lessZ target e then roundAligned fmt s (zmul m (shiftScale (zsub e target))) target
  else roundAligned fmt s m e.
Definition normalizeDyadic (fmt : BinaryFloatFormat) (s : bool) (m e : Z) :=
  if zeroZ m then ieeeZero s else alignDyadic fmt s m e (preferredExponent fmt m e).

Definition fieldBits (fmt : BinaryFloatFormat) (s : bool) (frac exp : Z) :=
  zadd (zmul (zadd (if s then exponentSpan fmt else 0) exp) (fractionSpan fmt)) frac.
Definition encodeClass (fmt : BinaryFloatFormat) (c : FloatClass) :=
  match c with
  | ieeeZero s => fieldBits fmt s 0 0
  | ieeeInfinity s => fieldBits fmt s 0 (zsub (exponentSpan fmt) 1)
  | ieeeNaN s p => fieldBits fmt s p (zsub (exponentSpan fmt) 1)
  | ieeeFinite s m e => if lessZ m (fractionSpan fmt) then fieldBits fmt s m 0
    else fieldBits fmt s (zsub m (fractionSpan fmt)) (zadd (zsub e (leastExponent fmt)) 1)
  end.

Definition absZ := Z.abs.
Definition observationClass (fmt : BinaryFloatFormat) (v : FloatObservation) :=
  match v with
  | bitPattern bits => decodeBits fmt bits
  | roundedValue z s => if zeroZ z then ieeeZero s else normalizeDyadic fmt (lessZ z 0) (absZ z) 0 end.

(* AArch64 preserves the NaN sign and quiets a NaN when changing format. *)
Definition quietPayload (fmt : BinaryFloatFormat) (p : Z) :=
  maxZ 1 (zmod (toZ (orBits (naturalBits p) (naturalBits (floorDiv (fractionSpan fmt) 2)))) (fractionSpan fmt)).
Definition widenPayload (p : Z) := quietPayload binary64 (zmul p 536870912).
Definition narrowPayload (p : Z) := quietPayload binary32 (maxZ 1 (floorDiv (quietPayload binary64 p) 536870912)).
Definition convertPayload (dst : BinaryFloatFormat) (p : Z) :=
  match dst with | binary32 => narrowPayload p | binary64 => widenPayload p end.
Definition convertClass (dst : BinaryFloatFormat) (c : FloatClass) :=
  match c with
  | ieeeZero s => ieeeZero s | ieeeInfinity s => ieeeInfinity s
  | ieeeFinite s m e => normalizeDyadic dst s m e
  | ieeeNaN s p => ieeeNaN s (convertPayload dst p)
  end.
Definition crossFormat (src dst : BinaryFloatFormat) (v : FloatObservation) :=
  bitPattern (encodeClass dst (convertClass dst (observationClass src v))).
Definition changeFormat (src dst : BinaryFloatFormat) (v : FloatObservation) :=
  match src, dst with
  | binary32, binary64 => crossFormat src dst v | binary64, binary32 => crossFormat src dst v
  | _, _ => v end.

Inductive FloatUnaryOp := floatNeg | floatNot.
Definition negClass (c : FloatClass) :=
  match c with
  | ieeeZero s => ieeeZero (boolNot s) | ieeeInfinity s => ieeeInfinity (boolNot s)
  | ieeeFinite s m e => ieeeFinite (boolNot s) m e | ieeeNaN s p => ieeeNaN (boolNot s) p end.
Definition negFloat (fmt : BinaryFloatFormat) (v : FloatObservation) :=
  bitPattern (encodeClass fmt (negClass (observationClass fmt v))).
Definition classIsZero (c : FloatClass) := match c with | ieeeZero _ => true | _ => false end.
Definition notFloat (fmt : BinaryFloatFormat) (v : FloatObservation) :=
  truthInt (classIsZero (observationClass fmt v)).

(* Canonical finite values of one format are ordered first by exponent,
   then by significand. Both encodings of zero occupy the same rank. *)
Definition classRank (c : FloatClass) : Z :=
  match c with
  | ieeeInfinity s => if s then 0 else 4
  | ieeeFinite s _ _ => if s then 1 else 3
  | _ => 2 end.
Definition orderInt (x y : Z) := if sameZ x y then 0 else if lessZ x y then zneg 1 else 1.
Definition orderMagnitude (m e n f : Z) := if sameZ e f then orderInt m n else orderInt e f.
Definition floatOrder (x y : FloatClass) : option Z :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ => None
  | ieeeFinite sx m e, ieeeFinite sy n f =>
      if sameZ (classRank x) (classRank y) then Some (signMagnitude sx (orderMagnitude m e n f))
      else Some (orderInt (classRank x) (classRank y))
  | _, _ => Some (orderInt (classRank x) (classRank y)) end.
Definition unorderedTest (op : CmpOp) := match op with | differentFrom => true | _ => false end.
Definition floatTest (op : CmpOp) (ord : option Z) :=
  match ord with
  | Some z => compareValues op z 0
  | None => unorderedTest op end.
Definition compareFloat (op : CmpOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) :=
  truthInt (floatTest op (floatOrder (observationClass fmt x) (observationClass fmt y))).

Definition commonFloatFormat (a b : BinaryFloatFormat) :=
  match a, b with | binary32, binary32 => binary32 | _, _ => binary64 end.
Definition compareFormatsAt (op : CmpOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) :=
  compareFloat op dst (changeFormat a dst x) (changeFormat b dst y).
Definition compareFormats (op : CmpOp) (a b : BinaryFloatFormat) (x y : FloatObservation) :=
  compareFormatsAt op a b (commonFloatFormat a b) x y.

(* AArch64 takes the first signaling NaN, then the first quiet NaN.
   Invalid operations without a NaN operand produce the positive default NaN. *)
Definition quietBitNumber (fmt : BinaryFloatFormat) : N :=
  match fmt with | binary32 => 22 | binary64 => 51 end.
Definition payloadBit := N.testbit.
Definition hasQuietBit (fmt : BinaryFloatFormat) (p : Z) :=
  payloadBit (naturalBits p) (quietBitNumber fmt).
Definition quietClass (fmt : BinaryFloatFormat) (s : bool) (p : Z) := ieeeNaN s (quietPayload fmt p).
Definition binaryNaN (fmt : BinaryFloatFormat) (x y : FloatClass) :=
  match x, y with
  | ieeeNaN sx px, ieeeNaN sy py =>
      if both (hasQuietBit fmt px) (boolNot (hasQuietBit fmt py))
      then quietClass fmt sy py else quietClass fmt sx px
  | ieeeNaN s p, _ | _, ieeeNaN s p => quietClass fmt s p
  | _, _ => ieeeNaN false (floorDiv (fractionSpan fmt) 2) end.

Definition minZ := Z.min. Definition xorSign := xorb. Definition sameSign := Bool.eqb.
Definition alignedMantissa (s : bool) (m e base : Z) :=
  signMagnitude s (zmul m (shiftScale (zsub e base))).
Definition normalizedSum (fmt : BinaryFloatFormat) (z e : Z) :=
  normalizeDyadic fmt (lessZ z 0) (absZ z) e.
Definition addFiniteAt (fmt : BinaryFloatFormat) (sx : bool) (m e : Z) (sy : bool) (n f base : Z) :=
  normalizedSum fmt (zadd (alignedMantissa sx m e base) (alignedMantissa sy n f base)) base.
Definition addClasses (fmt : BinaryFloatFormat) (nan x y : FloatClass) :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ => nan
  | ieeeInfinity sx, ieeeInfinity sy => if sameSign sx sy then x else nan
  | ieeeInfinity _, _ => x | _, ieeeInfinity _ => y
  | ieeeZero sx, ieeeZero sy => ieeeZero (both sx sy)
  | ieeeZero _, _ => y | _, ieeeZero _ => x
  | ieeeFinite sx m e, ieeeFinite sy n f => addFiniteAt fmt sx m e sy n f (minZ e f) end.
Definition multiplyClasses (fmt : BinaryFloatFormat) (nan x y : FloatClass) :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ | ieeeInfinity _, ieeeZero _ | ieeeZero _, ieeeInfinity _ => nan
  | ieeeInfinity sx, ieeeInfinity sy | ieeeInfinity sx, ieeeFinite sy _ _ | ieeeFinite sx _ _, ieeeInfinity sy =>
      ieeeInfinity (xorSign sx sy)
  | ieeeZero sx, ieeeZero sy | ieeeZero sx, ieeeFinite sy _ _ | ieeeFinite sx _ _, ieeeZero sy =>
      ieeeZero (xorSign sx sy)
  | ieeeFinite sx m e, ieeeFinite sy n f => roundAligned fmt (xorSign sx sy) (zmul m n) (zadd e f) end.
Definition ringClasses (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatClass) :=
  match op with
  | sumOp => addClasses fmt (binaryNaN fmt x y) x y
  | differenceOp => addClasses fmt (binaryNaN fmt x y) x (negClass y)
  | productOp => multiplyClasses fmt (binaryNaN fmt x y) x y end.
Definition floatRing (op : RingOp) (fmt : BinaryFloatFormat) (x y : FloatObservation) :=
  bitPattern (encodeClass fmt (ringClasses op fmt (observationClass fmt x) (observationClass fmt y))).

Definition floatRingAt (op : RingOp) (a b dst : BinaryFloatFormat) (x y : FloatObservation) :=
  floatRing op dst (changeFormat a dst x) (changeFormat b dst y).
Definition floatRingFormats (op : RingOp) (a b : BinaryFloatFormat) (x y : FloatObservation) :=
  floatRingAt op a b (commonFloatFormat a b) x y.

(* Keep the quotient remainder until the final rounding decision. When
   significance is dropped, a nonzero tail changes an exact half into above-half. *)
Definition quotientExponent (fmt : BinaryFloatFormat) (m e n f : Z) :=
  minZ (maxZ (zsub (zsub (zadd (digitsOf m) e) (zadd (digitsOf n) f)) (floatPrecision fmt)) (leastExponent fmt))
       (zsub e f).
Definition stickyQuotient (q d : Z) :=
  if lessZ (zmul 2 (zmod q d)) d then floorDiv q d else zadd (floorDiv q d) 1.
Definition chooseQuotient (q r n k : Z) :=
  if zeroZ k then nearestQuotient q r n else
  if zeroZ r then roundedQuotient q (shiftScale k) else stickyQuotient q (shiftScale k).
Definition quotientCarry (fmt : BinaryFloatFormat) (s : bool) (q r n e k : Z) :=
  normalizeCarry fmt s (chooseQuotient q r n k) (zadd e k).
Definition quotientRound (fmt : BinaryFloatFormat) (s : bool) (q r n e : Z) :=
  quotientCarry fmt s q r n e (dropCount fmt q e).
Definition divideScaled (fmt : BinaryFloatFormat) (s : bool) (num n base : Z) :=
  quotientRound fmt s (floorDiv num n) (zmod num n) n base.
Definition divideFiniteAt (fmt : BinaryFloatFormat) (s : bool) (m e n f base : Z) :=
  divideScaled fmt s (zmul m (shiftScale (zsub (zsub e f) base))) n base.
Definition divideClasses (fmt : BinaryFloatFormat) (x y : FloatClass) :=
  match x, y with
  | ieeeNaN _ _, _ | _, ieeeNaN _ _ | ieeeInfinity _, ieeeInfinity _ | ieeeZero _, ieeeZero _ => binaryNaN fmt x y
  | ieeeInfinity sx, ieeeFinite sy _ _ | ieeeInfinity sx, ieeeZero sy | ieeeFinite sx _ _, ieeeZero sy =>
      ieeeInfinity (xorSign sx sy)
  | ieeeFinite sx _ _, ieeeInfinity sy | ieeeZero sx, ieeeInfinity sy | ieeeZero sx, ieeeFinite sy _ _ =>
      ieeeZero (xorSign sx sy)
  | ieeeFinite sx m e, ieeeFinite sy n f =>
      divideFiniteAt fmt (xorSign sx sy) m e n f (quotientExponent fmt m e n f) end.
Definition floatQuotient (fmt : BinaryFloatFormat) (x y : FloatObservation) :=
  bitPattern (encodeClass fmt (divideClasses fmt (observationClass fmt x) (observationClass fmt y))).
Definition floatQuotientAt (a b dst : BinaryFloatFormat) (x y : FloatObservation) :=
  floatQuotient dst (changeFormat a dst x) (changeFormat b dst y).
Definition floatQuotientFormats (a b : BinaryFloatFormat) (x y : FloatObservation) :=
  floatQuotientAt a b (commonFloatFormat a b) x y.

Inductive ScalarKind := scalarInt (k : IntKind) | scalarFloat (fmt : BinaryFloatFormat).
Inductive ScalarTree :=
  | integerLeaf (a : IntTree) | floatingLeaf (a : FloatTree)
  | scalarCast (dst : ScalarKind) (a : ScalarTree)
  | scalarUnary (op : FloatUnaryOp) (a : ScalarTree)
  | scalarCompare (op : CmpOp) (l r : ScalarTree)
  | scalarRing (op : RingOp) (l r : ScalarTree)
  | scalarDivide (l r : ScalarTree).
Inductive ScalarObservation := integerResult (z : Z) | floatResult (v : FloatObservation).

Definition unaryKind (op : FloatUnaryOp) (k : ScalarKind) :=
  match op with | floatNeg => k | floatNot => scalarInt s32 end.
Definition ringKind (a b : ScalarKind) :=
  match a, b with
  | scalarFloat f, scalarFloat g => scalarFloat (commonFloatFormat f g)
  | _, _ => scalarInt s32 end.
Fixpoint scalarKind (t : ScalarTree) := match t with
  | integerLeaf a => scalarInt (integerKind a)
  | floatingLeaf a => scalarFloat (floatKind a)
  | scalarCompare _ _ _ => scalarInt s32
  | scalarRing _ l r | scalarDivide l r => ringKind (scalarKind l) (scalarKind r)
  | scalarCast dst _ => dst | scalarUnary op a => unaryKind op (scalarKind a) end.

Definition castObservation (src dst : ScalarKind) (v : ScalarObservation) :=
  match src, dst, v with
  | scalarFloat srcFmt, scalarFloat dstFmt, floatResult obs => Some (floatResult (changeFormat srcFmt dstFmt obs))
  | scalarFloat fmt, scalarInt k, floatResult obs => bind1 (fun z => Some (integerResult z)) (floatToInt fmt k obs)
  | scalarInt _, scalarFloat fmt, integerResult z => Some (floatResult (integerObservation fmt z))
  | scalarInt _, scalarInt k, integerResult z => Some (integerResult (convertInt k z))
  | _, _, _ => None end.

Definition evalFloatUnary (op : FloatUnaryOp) (fmt : BinaryFloatFormat) (v : FloatObservation) :=
  match op with | floatNeg => floatResult (negFloat fmt v) | floatNot => integerResult (notFloat fmt v) end.
Definition unaryObservation (op : FloatUnaryOp) (src : ScalarKind) (o : ScalarObservation) :=
  match src, o with
  | scalarFloat fmt, floatResult v => Some (evalFloatUnary op fmt v)
  | _, _ => None end.

Definition compareObservation (op : CmpOp) (a b : ScalarKind) (x y : ScalarObservation) :=
  match a, b, x, y with
  | scalarFloat f, scalarFloat g, floatResult ox, floatResult oy => Some (integerResult (compareFormats op f g ox oy))
  | _, _, _, _ => None end.

Definition arithmeticObservation (value : BinaryFloatFormat -> BinaryFloatFormat ->
    FloatObservation -> FloatObservation -> FloatObservation)
    (a b : ScalarKind) (x y : ScalarObservation) :=
  match a, b, x, y with
  | scalarFloat f, scalarFloat g, floatResult ox, floatResult oy => Some (floatResult (value f g ox oy))
  | _, _, _, _ => None end.
Definition ringObservation (op : RingOp) := arithmeticObservation (floatRingFormats op).
Fixpoint scalarMeaning (lookup : N -> option (IntKind * Z)) (t : ScalarTree) : option ScalarObservation :=
  match t with
  | integerLeaf a => bind1 (fun z => Some (integerResult z)) (intMeaning lookup a)
  | floatingLeaf a => bind1 (fun v => Some (floatResult v)) (floatMeaning lookup a)
  | scalarDivide l r => bind2 (arithmeticObservation floatQuotientFormats (scalarKind l) (scalarKind r))
                             (scalarMeaning lookup l) (scalarMeaning lookup r)
  | scalarRing op l r => bind2 (ringObservation op (scalarKind l) (scalarKind r))
                               (scalarMeaning lookup l) (scalarMeaning lookup r)
  | scalarCompare op l r => bind2 (compareObservation op (scalarKind l) (scalarKind r))
                                  (scalarMeaning lookup l) (scalarMeaning lookup r)
  | scalarUnary op a => bind1 (unaryObservation op (scalarKind a)) (scalarMeaning lookup a)
  | scalarCast dst a => bind1 (castObservation (scalarKind a) dst) (scalarMeaning lookup a)
  end.

Local Open Scope N_scope.
Definition scalarCastTag (c : N) :=
  match c with
  | 48 => Some (scalarInt s8) | 49 => Some (scalarInt u8)
  | 50 => Some (scalarInt s16) | 51 => Some (scalarInt u16)
  | 52 => Some (scalarInt s32) | 53 => Some (scalarInt u32)
  | 54 => Some (scalarInt s64) | 55 => Some (scalarInt u64)
  | 83 => Some (scalarFloat binary32) | 68 => Some (scalarFloat binary64)
  | _ => None end.
Definition addScalarCast (c : N) (a : ScalarTree) :=
  match scalarCastTag c with
  | Some dst => Some (scalarCast dst a)
  | None => None end.
Definition addFloatUnary (op : FloatUnaryOp) (a : ScalarTree) :=
  match scalarKind a with | scalarFloat _ => Some (scalarUnary op a) | _ => None end.
Definition addScalarOp (c : N) (a : ScalarTree) :=
  if sameN c 78 then addFloatUnary floatNeg a else
  if sameN c 33 then addFloatUnary floatNot a else addScalarCast c a.
Definition addFloatBinary (node : ScalarTree -> ScalarTree -> ScalarTree) (l r : ScalarTree) :=
  match scalarKind l, scalarKind r with
  | scalarFloat _, scalarFloat _ => Some (node l r) | _, _ => None end.
Definition addFloatCompare (op : CmpOp) := addFloatBinary (scalarCompare op).

(* The B envelope reuses the integer tree's self-delimiting postfix encoding.
   Its internal nodes frame syntax only. Integer leaves retain their original
   tree, and floating leaves use the same literal and conversion decoder. *)
Definition tagNumber := Z.to_N.
Definition packetFloatLeaf (tag : Z) (a : IntTree) :=
  bind1 (fun f => Some (floatingLeaf f)) (readFloatNode (tagNumber tag) a).
Fixpoint decodeScalarPacket (p : IntTree) : option ScalarTree :=
  match p with
  | intUnary opposite a => Some (integerLeaf a)
  | intBit bitAnd (intLit u8 tag) a => packetFloatLeaf tag a
  | intBit bitOr (intLit u8 tag) a => bind1 (addScalarOp (tagNumber tag)) (decodeScalarPacket a)
  | intDiv quotient l r => bind2 (addFloatBinary scalarDivide) (decodeScalarPacket l) (decodeScalarPacket r)
  | intRing op l r => bind2 (addFloatBinary (scalarRing op)) (decodeScalarPacket l) (decodeScalarPacket r)
  | intCompare op l r => bind2 (addFloatCompare op) (decodeScalarPacket l) (decodeScalarPacket r)
  | _ => None end.
Fixpoint decodeScalarChars (w : list ascii) : option ScalarTree :=
  match w with
  | nil => None
  | c :: rest =>
    if sameN (byteCode c) 73 then bind1 (fun a => Some (integerLeaf a)) (decodeInt (fromLetters rest)) else
    if sameN (byteCode c) 70 then bind1 (fun a => Some (floatingLeaf a)) (decodeFloat (fromLetters rest)) else
    if sameN (byteCode c) 66 then bind1 decodeScalarPacket (decodeInt (fromLetters rest)) else
    bind1 (addScalarOp (byteCode c)) (decodeScalarChars rest)
  end.
Definition decodeScalar (w : string) := decodeScalarChars (letters w).
Definition scalarWordValue (lookup : N -> option (IntKind * Z)) (w : string) :=
  bind1 (scalarMeaning lookup) (decodeScalar w).
