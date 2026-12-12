From LeanCProof Require Import I32Model.
From Stdlib Require Import ZArith.
Local Open Scope Z_scope.

(* These definitions are also elaborated by Lean. The signed representative
   is the unique two's-complement value in the destination's interval. *)
Inductive IntKind := s8 | u8 | s16 | u16 | s32 | u32 | s64 | u64.

Definition span (k : IntKind) : Z :=
  match k with
  | s8 | u8 => 256 | s16 | u16 => 65536
  | s32 | u32 => 4294967296 | s64 | u64 => 18446744073709551616
  end.
Definition lowerBound (k : IntKind) : Z :=
  match k with
  | s8 => zneg 128 | s16 => zneg 32768
  | s32 => zneg 2147483648 | s64 => zneg 9223372036854775808 | _ => 0
  end.
Definition convertInt (k : IntKind) (z : Z) : Z :=
  zadd (zmod (zsub z (lowerBound k)) (span k)) (lowerBound k).

Definition promoteInt (k : IntKind) :=
  match k with | s8 | u8 | s16 | u16 => s32 | _ => k end.

Definition commonInt (a b : IntKind) :=
  match a, b with
  | u64, _ | _, u64 => u64 | s64, _ | _, s64 => s64
  | u32, _ | _, u32 => u32 | _, _ => s32
  end.

Definition checkInt (k : IntKind) (z : Z) : option Z :=
  if leZ (lowerBound k) z then
    if leZ (zadd (lowerBound k) (span k)) z then None else Some z
  else None.

(* +, - and * are exact for defined signed results and reduce at the common
   arithmetic width for unsigned results. *)
Inductive RingOp := sumOp | differenceOp | productOp.
Definition ringValue (op : RingOp) (x y : Z) :=
  match op with | sumOp => zadd x y | differenceOp => zsub x y | productOp => zmul x y end.
Definition finishInt (k : IntKind) (z : Z) :=
  match k with
  | u8 | u16 | u32 | u64 => Some (convertInt k z)
  | _ => checkInt k z
  end.
Definition ringAt (op : RingOp) (k : IntKind) (x y : Z) :=
  finishInt k (ringValue op (convertInt k x) (convertInt k y)).

Inductive DivOp := quotient | remainder.
Definition divValue (op : DivOp) (x y : Z) :=
  match op with | quotient => zquot x y | remainder => zrem x y end.
Definition sameZ := Z.eqb. Definition either := orb.
Definition invalidDiv (k : IntKind) (x y : Z) :=
  either (zeroZ y) (both (sameZ x (lowerBound k)) (sameZ y (zneg 1))).
Definition divideValues (op : DivOp) (k : IntKind) (x y : Z) :=
  if invalidDiv k x y then None else Some (divValue op x y).
Definition divisionAt (op : DivOp) (k : IntKind) (x y : Z) :=
  divideValues op k (convertInt k x) (convertInt k y).

Inductive UnaryIntOp := opposite | complement | logicalNot.
Definition unaryResultKind (op : UnaryIntOp) (k : IntKind) :=
  match op with | logicalNot => s32 | _ => k end.
Definition truthInt (b : bool) : Z := if b then 1 else 0.
Definition complementValue (x : Z) := zsub (zneg x) 1.
Definition unaryAt (op : UnaryIntOp) (k : IntKind) (x : Z) : option Z :=
  match op with
  | opposite => finishInt k (zneg x)
  | complement => Some (convertInt k (complementValue x))
  | logicalNot => Some (truthInt (zeroZ x))
  end.

Inductive BitOp := bitAnd | bitOr | bitXor.
Definition naturalBits := Z.to_N. Definition andBits := N.land.
Definition orBits := N.lor. Definition xorBits := N.lxor.
Definition bitValue (op : BitOp) (x y : N) :=
  match op with | bitAnd => andBits x y | bitOr => orBits x y | bitXor => xorBits x y end.
Definition unsignedBits (k : IntKind) (x : Z) := naturalBits (zmod x (span k)).
Definition bitAt (op : BitOp) (k : IntKind) (x y : Z) :=
  convertInt k (toZ (bitValue op (unsignedBits k x) (unsignedBits k y))).

Inductive CmpOp := equalTo | differentFrom | lessThan | atMost | greaterThan | atLeast.
Definition lessZ := Z.ltb. Definition boolNot := negb.
Definition compareValues (op : CmpOp) (x y : Z) :=
  match op with
  | equalTo => sameZ x y | differentFrom => boolNot (sameZ x y)
  | lessThan => lessZ x y | atMost => leZ x y | greaterThan => lessZ y x | atLeast => leZ y x
  end.
Definition compareAt (op : CmpOp) (k : IntKind) (x y : Z) :=
  truthInt (compareValues op (convertInt k x) (convertInt k y)).

Inductive ShiftOp := shiftLeft | shiftRight.
Definition width (k : IntKind) : Z :=
  match k with | s8 | u8 => 8 | s16 | u16 => 16 | s32 | u32 => 32 | s64 | u64 => 64 end.
Definition powerTwo := N.pow 2. Definition floorDiv := Z.div.
(* This arithmetic specification contains no division or remainder operation.
   Its two kernel interpretations characterize the primitive pair at all signs. *)
Definition floorPair (x y q r : Z) :=
  if zeroZ y then both (zeroZ q) (sameZ r x) else
    both (sameZ (zadd r (zmul y q)) x)
      (if lessZ 0 y then both (leZ 0 r) (lessZ r y) else both (lessZ y r) (leZ r 0)).
Definition shiftScale (n : Z) := toZ (powerTwo (naturalBits n)).
Definition countOK (k : IntKind) (n : Z) := both (leZ 0 n) (lessZ n (width k)).
Definition shiftValues (op : ShiftOp) (k : IntKind) (x n : Z) :=
  match op with
  | shiftLeft => if leZ 0 x then finishInt k (zmul x (shiftScale n)) else None
  | shiftRight => Some (floorDiv x (shiftScale n))
  end.
Definition shiftAt (op : ShiftOp) (k : IntKind) (x n : Z) :=
  if countOK k n then shiftValues op k x n else None.

Inductive IntTree :=
  | intLit (k : IntKind) (z : Z)
  | intSlot (k : IntKind) (i : N)
  | intCast (k : IntKind) (a : IntTree)
  | intRing (op : RingOp) (l r : IntTree)
  | intDiv (op : DivOp) (l r : IntTree)
  | intUnary (op : UnaryIntOp) (a : IntTree)
  | intBit (op : BitOp) (l r : IntTree)
  | intCompare (op : CmpOp) (l r : IntTree)
  | intShift (op : ShiftOp) (l r : IntTree).

Fixpoint integerKind (t : IntTree) : IntKind :=
  match t with
  | intLit k _ | intSlot k _ | intCast k _ => k
  | intShift _ l _ => promoteInt (integerKind l)
  | intCompare _ _ _ => s32
  | intUnary op a => unaryResultKind op (promoteInt (integerKind a))
  | intRing _ l r | intDiv _ l r | intBit _ l r => commonInt (integerKind l) (integerKind r) end.
Definition kindNumber (k : IntKind) : N :=
  match k with | s8 => 0 | u8 => 1 | s16 => 2 | u16 => 3
               | s32 => 4 | u32 => 5 | s64 => 6 | u64 => 7 end.
Definition sameN := N.eqb.
Definition declKind := @fst IntKind Z. Definition declValue := @snd IntKind Z.
Definition readDeclared (k : IntKind) (entry : IntKind * Z) :=
  if sameN (kindNumber k) (kindNumber (declKind entry)) then checkInt k (declValue entry) else None.
Fixpoint intMeaning (lookup : N -> option (IntKind * Z)) (t : IntTree) : option Z :=
  match t with
  | intLit k z => checkInt k z
  | intSlot k i => bind1 (readDeclared k) (lookup i)
  | intRing op l r => bind2 (ringAt op (commonInt (integerKind l) (integerKind r)))
                            (intMeaning lookup l) (intMeaning lookup r)
  | intDiv op l r => bind2 (divisionAt op (commonInt (integerKind l) (integerKind r)))
                           (intMeaning lookup l) (intMeaning lookup r)
  | intUnary op a => bind1 (unaryAt op (promoteInt (integerKind a))) (intMeaning lookup a)
  | intBit op l r => bind2 (fun x y => Some (bitAt op (commonInt (integerKind l) (integerKind r)) x y))
                           (intMeaning lookup l) (intMeaning lookup r)
  | intCompare op l r => bind2 (fun x y => Some (compareAt op (commonInt (integerKind l) (integerKind r)) x y))
                               (intMeaning lookup l) (intMeaning lookup r)
  | intShift op l r => bind2 (shiftAt op (promoteInt (integerKind l))) (intMeaning lookup l) (intMeaning lookup r)
  | intCast k a => bind1 (fun z => Some (convertInt k z)) (intMeaning lookup a)
  end.

(* Each instruction has a three-bit integer kind in its low bits. The four
   eight-byte ASCII groups start at 64 (positive literal), 72 (negative
   literal), 80 (slot) and 88 (cast). Binary digits precede leaf instructions. *)
From Stdlib Require Import Ascii List String.
Import ListNotations.
Local Open Scope N_scope.
Definition kindOfNumber (n : N) :=
  match n with | 0 => s8 | 1 => u8 | 2 => s16 | 3 => u16
               | 4 => s32 | 5 => u32 | 6 => s64 | _ => u64 end.
Record IntState := intState { numeral : option N; operands : list IntTree }.
Definition currentNumber (s : IntState) : N :=
  match numeral s with | Some n => n | None => 0 end.
Definition addDigit (s : IntState) (bit : N) :=
  intState (Some (2 * currentNumber s + bit)) (operands s).
Definition group := fun n : N => n / 8. Definition member := fun n : N => n mod 8.
Definition unaryTop (s : IntState) (make : IntTree -> IntTree) :=
  match numeral s, operands s with
  | None, a :: rest => Some (intState None (make a :: rest)) | _, _ => None end.
Definition castTop (s : IntState) (k : IntKind) :=
  unaryTop s (intCast k).
Definition readIntOp (s : IntState) (g : N) (k : IntKind) : option IntState :=
  match g with
  | 8 => Some (intState None (intLit k (toZ (currentNumber s)) :: operands s))
  | 9 => Some (intState None (intLit k (zsub (zneg 1) (toZ (currentNumber s))) :: operands s))
  | 10 => Some (intState None (intSlot k (currentNumber s) :: operands s))
  | 11 => castTop s k
  | _ => None
  end.
Definition binaryTop (s : IntState) (make : IntTree -> IntTree -> IntTree) :=
  match numeral s, operands s with
  | None, r :: l :: rest => Some (intState None (make l r :: rest)) | _, _ => None end.
Definition ringTop (s : IntState) (op : RingOp) :=
  binaryTop s (intRing op).
Definition intStep (c : N) (s : IntState) :=
  match c with
  | 43 => ringTop s sumOp | 45 => ringTop s differenceOp | 42 => ringTop s productOp
  | 47 => binaryTop s (intDiv quotient) | 37 => binaryTop s (intDiv remainder)
  | 110 => unaryTop s (intUnary opposite) | 126 => unaryTop s (intUnary complement)
  | 33 => unaryTop s (intUnary logicalNot)
  | 38 => binaryTop s (intBit bitAnd) | 124 => binaryTop s (intBit bitOr) | 120 => binaryTop s (intBit bitXor)
  | 61 => binaryTop s (intCompare equalTo) | 100 => binaryTop s (intCompare differentFrom)
  | 60 => binaryTop s (intCompare lessThan) | 108 => binaryTop s (intCompare atMost)
  | 62 => binaryTop s (intCompare greaterThan) | 103 => binaryTop s (intCompare atLeast)
  | 115 => binaryTop s (intShift shiftLeft) | 114 => binaryTop s (intShift shiftRight)
  | 48 => Some (addDigit s 0) | 49 => Some (addDigit s 1)
  | _ => readIntOp s (group c) (kindOfNumber (member c))
  end.
Fixpoint intScan (w : list ascii) (s : IntState) : option IntState :=
  match w with
  | nil => Some s
  | c :: rest => bind1 (intScan rest) (intStep (byteCode c) s)
  end.
Definition decodeInt (w : string) :=
  match intScan (letters w) (intState None nil) with
  | Some (intState None (t :: nil)) => Some t | _ => None end.
Definition intWordValue (lookup : N -> option (IntKind * Z)) (w : string) :=
  bind1 (intMeaning lookup) (decodeInt w).
