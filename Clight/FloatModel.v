From Stdlib Require Import ZArith String.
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
