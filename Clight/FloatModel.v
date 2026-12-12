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

Inductive ScalarKind := scalarInt (k : IntKind) | scalarFloat (fmt : BinaryFloatFormat).
Inductive ScalarTree :=
  | integerLeaf (a : IntTree) | floatingLeaf (a : FloatTree)
  | scalarCast (dst : ScalarKind) (a : ScalarTree).
Inductive ScalarObservation := integerResult (z : Z) | floatResult (v : FloatObservation).

Definition scalarKind (t : ScalarTree) := match t with
  | integerLeaf a => scalarInt (integerKind a)
  | floatingLeaf a => scalarFloat (floatKind a)
  | scalarCast dst _ => dst end.

Definition castObservation (src dst : ScalarKind) (v : ScalarObservation) :=
  match src, dst, v with
  | scalarFloat fmt, scalarInt k, floatResult obs => bind1 (fun z => Some (integerResult z)) (floatToInt fmt k obs)
  | scalarInt _, scalarFloat fmt, integerResult z => Some (floatResult (integerObservation fmt z))
  | scalarInt _, scalarInt k, integerResult z => Some (integerResult (convertInt k z))
  | _, _, _ => None end.

Fixpoint scalarMeaning (lookup : N -> option (IntKind * Z)) (t : ScalarTree) : option ScalarObservation :=
  match t with
  | integerLeaf a => bind1 (fun z => Some (integerResult z)) (intMeaning lookup a)
  | floatingLeaf a => bind1 (fun v => Some (floatResult v)) (floatMeaning lookup a)
  | scalarCast dst a => bind1 (castObservation (scalarKind a) dst) (scalarMeaning lookup a)
  end.

Local Open Scope N_scope.
Definition addFloatCast (fmt : BinaryFloatFormat) (a : ScalarTree) :=
  match scalarKind a with | scalarInt _ => Some (scalarCast (scalarFloat fmt) a) | _ => None end.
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
  | Some (scalarInt k) => Some (scalarCast (scalarInt k) a)
  | Some (scalarFloat fmt) => addFloatCast fmt a
  | None => None end.
Fixpoint decodeScalarChars (w : list ascii) : option ScalarTree :=
  match w with
  | nil => None
  | c :: rest =>
    if sameN (byteCode c) 73 then bind1 (fun a => Some (integerLeaf a)) (decodeInt (fromLetters rest)) else
    if sameN (byteCode c) 70 then bind1 (fun a => Some (floatingLeaf a)) (decodeFloat (fromLetters rest)) else
    bind1 (addScalarCast (byteCode c)) (decodeScalarChars rest)
  end.
Definition decodeScalar (w : string) := decodeScalarChars (letters w).
Definition scalarWordValue (lookup : N -> option (IntKind * Z)) (w : string) :=
  bind1 (scalarMeaning lookup) (decodeScalar w).
