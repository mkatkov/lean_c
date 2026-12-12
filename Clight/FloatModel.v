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
