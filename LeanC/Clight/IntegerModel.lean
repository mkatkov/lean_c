import LeanC.Clight.Model

namespace LeanC.Clight.IntegerModel
open LeanC.Clight.Model (zmod floorDiv)

inductive IntKind where | s8 | u8 | s16 | u16 | s32 | u32 | s64 | u64
  deriving DecidableEq
open IntKind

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
open Model (bind1 bind2)
open List

def span (k : IntKind) : Int :=
  match k with
  | s8 | u8 => 256 | s16 | u16 => 65536
  | s32 | u32 => 4294967296 | s64 | u64 => 18446744073709551616
def lowerBound (k : IntKind) : Int :=
  match k with
  | s8 => -128 | s16 => -32768
  | s32 => -2147483648 | s64 => -9223372036854775808 | _ => 0
def convertInt (k : IntKind) (z : Int) : Int :=
  zadd (zmod (zsub z (lowerBound k)) (span k)) (lowerBound k)
def promoteInt (k : IntKind) : IntKind := match k with | s8 | u8 | s16 | u16 => s32 | _ => k
def commonInt (a b : IntKind) : IntKind :=
  match a, b with
  | u64, _ | _, u64 => u64 | s64, _ | _, s64 => s64
  | u32, _ | _, u32 => u32 | _, _ => s32

inductive RingOp where | sumOp | differenceOp | productOp
open RingOp
private abbrev zmul (x y : Int) := x * y
def ringValue (op : RingOp) (x y : Int) : Int :=
  match op with | sumOp => zadd x y | differenceOp => zsub x y | productOp => zmul x y

inductive DivOp where | quotient | remainder
open DivOp
private abbrev zquot := Int.tdiv
private abbrev zrem := Int.tmod
private abbrev zeroZ (z : Int) := decide (z = 0)
private abbrev sameZ (x y : Int) := decide (x = y)
private abbrev either := Bool.or
private abbrev both := Bool.and
def divValue (op : DivOp) (x y : Int) : Int :=
  match op with | quotient => zquot x y | remainder => zrem x y
def invalidDiv (k : IntKind) (x y : Int) : Bool :=
  either (zeroZ y) (both (sameZ x (lowerBound k)) (sameZ y (zneg 1)))
def divideValues (op : DivOp) (k : IntKind) (x y : Int) : Option Int :=
  if invalidDiv k x y then None else Some (divValue op x y)
def divisionAt (op : DivOp) (k : IntKind) (x y : Int) : Option Int :=
  divideValues op k (convertInt k x) (convertInt k y)

inductive UnaryIntOp where | opposite | complement | logicalNot
open UnaryIntOp
def unaryResultKind (op : UnaryIntOp) (k : IntKind) : IntKind :=
  match op with | logicalNot => s32 | _ => k
def truthInt (b : Bool) : Int := if b then 1 else 0
def complementValue (x : Int) : Int := zsub (zneg x) 1

inductive BitOp where | bitAnd | bitOr | bitXor
open BitOp
private abbrev naturalBits := Int.toNat
private abbrev andBits := Nat.land
private abbrev orBits := Nat.lor
private abbrev xorBits := Nat.xor
def bitValue (op : BitOp) (x y : Nat) : Nat :=
  match op with | bitAnd => andBits x y | bitOr => orBits x y | bitXor => xorBits x y
def unsignedBits (k : IntKind) (x : Int) : Nat := naturalBits (zmod x (span k))
def bitAt (op : BitOp) (k : IntKind) (x y : Int) : Int :=
  convertInt k (toZ (bitValue op (unsignedBits k x) (unsignedBits k y)))

inductive CmpOp where | equalTo | differentFrom | lessThan | atMost | greaterThan | atLeast
open CmpOp
private abbrev lessZ (x y : Int) := decide (x < y)
private abbrev boolNot := Bool.not
def compareValues (op : CmpOp) (x y : Int) : Bool :=
  match op with
  | equalTo => sameZ x y | differentFrom => boolNot (sameZ x y)
  | lessThan => lessZ x y | atMost => leZ x y | greaterThan => lessZ y x | atLeast => leZ y x
def compareAt (op : CmpOp) (k : IntKind) (x y : Int) : Int :=
  truthInt (compareValues op (convertInt k x) (convertInt k y))

inductive ShiftOp where | shiftLeft | shiftRight
  deriving DecidableEq
open ShiftOp
def width (k : IntKind) : Int :=
  match k with | s8 | u8 => 8 | s16 | u16 => 16 | s32 | u32 => 32 | s64 | u64 => 64
private abbrev powerTwo (n : Nat) : Nat := 2 ^ n
def floorPair (x y q r : Int) : Bool :=
  if zeroZ y then both (zeroZ q) (sameZ r x) else
    both (sameZ (zadd r (zmul y q)) x)
      (if lessZ 0 y then both (leZ 0 r) (lessZ r y) else both (lessZ y r) (leZ r 0))

theorem floorPair_exact (x y q r : Int) :
    floorPair x y q r = true ↔ floorDiv x y = q ∧ zmod x y = r := by
  by_cases zero : y = 0
  · subst y
    simp only [floorPair, zeroZ, sameZ, both, decide_true, if_true, Bool.and_eq_true,
      decide_eq_true_eq, floorDiv, zmod, Int.fdiv_zero, Int.fmod_zero]
    exact ⟨fun ⟨a, b⟩ => ⟨a.symm, b.symm⟩, fun ⟨a, b⟩ => ⟨a.symm, b.symm⟩⟩
  · by_cases pos : 0 < y
    · simpa [floorPair, zeroZ, sameZ, lessZ, leZ, both, zadd, zmul, zero, pos] using
        (Int.fdiv_fmod_unique (a := x) (q := q) (r := r) pos).symm
    · simpa [floorPair, zeroZ, sameZ, lessZ, leZ, both, zadd, zmul, zero, pos] using
        (Int.fdiv_fmod_unique' (a := x) (q := q) (r := r) (by omega : y < 0)).symm

def shiftScale (n : Int) : Int := toZ (powerTwo (naturalBits n))
def countOK (k : IntKind) (n : Int) : Bool := both (leZ 0 n) (lessZ n (width k))

inductive IntTree where
  | intLit (k : IntKind) (z : Int)
  | intSlot (k : IntKind) (i : Nat)
  | intCast (k : IntKind) (a : IntTree)
  | intRing (op : RingOp) (l r : IntTree)
  | intDiv (op : DivOp) (l r : IntTree)
  | intUnary (op : UnaryIntOp) (a : IntTree)
  | intBit (op : BitOp) (l r : IntTree)
  | intCompare (op : CmpOp) (l r : IntTree)
  | intShift (op : ShiftOp) (l r : IntTree)
open IntTree

def integerKind (t : IntTree) : IntKind :=
  match t with
  | intLit k _ | intSlot k _ | intCast k _ => k
  | intShift _ l _ => promoteInt (integerKind l)
  | intCompare _ _ _ => s32
  | intUnary op a => unaryResultKind op (promoteInt (integerKind a))
  | intRing _ l r | intDiv _ l r | intBit _ l r => commonInt (integerKind l) (integerKind r)
def checkInt (k : IntKind) (z : Int) : Option Int :=
  if leZ (lowerBound k) z then
    if leZ (zadd (lowerBound k) (span k)) z then None else Some z
  else None
def finishInt (k : IntKind) (z : Int) : Option Int :=
  match k with
  | u8 | u16 | u32 | u64 => Some (convertInt k z)
  | _ => checkInt k z
def unaryAt (op : UnaryIntOp) (k : IntKind) (x : Int) : Option Int :=
  match op with
  | opposite => finishInt k (zneg x)
  | complement => Some (convertInt k (complementValue x))
  | logicalNot => Some (truthInt (zeroZ x))
def shiftValues (op : ShiftOp) (k : IntKind) (x n : Int) : Option Int :=
  match op with
  | shiftLeft => if leZ 0 x then finishInt k (zmul x (shiftScale n)) else None
  | shiftRight => Some (floorDiv x (shiftScale n))
def shiftAt (op : ShiftOp) (k : IntKind) (x n : Int) : Option Int :=
  if countOK k n then shiftValues op k x n else None
def ringAt (op : RingOp) (k : IntKind) (x y : Int) : Option Int :=
  finishInt k (ringValue op (convertInt k x) (convertInt k y))
def kindNumber (k : IntKind) : Nat :=
  match k with | s8 => 0 | u8 => 1 | s16 => 2 | u16 => 3
               | s32 => 4 | u32 => 5 | s64 => 6 | u64 => 7
theorem invalidDiv_false {k x y} : invalidDiv k x y = false ↔
    y ≠ 0 ∧ (x = lowerBound k → y ≠ -1) := by
  simp [invalidDiv, either, both, zeroZ, sameZ, zneg]

def readDeclared (k : IntKind) (entry : IntKind × Int) : Option Int :=
  if sameN (kindNumber k) (kindNumber (declKind entry)) then checkInt k (declValue entry) else None
def intMeaning (lookup : Nat → Option (IntKind × Int)) (t : IntTree) : Option Int :=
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

def InRange (k : IntKind) (z : Int) : Prop := lowerBound k ≤ z ∧ z < lowerBound k + span k
instance (k : IntKind) (z : Int) : Decidable (InRange k z) :=
  inferInstanceAs (Decidable (_ ∧ _))

theorem countOK_true {k n} : countOK k n = true ↔ 0 ≤ n ∧ n < width k := by
  simp [countOK, both, leZ, lessZ]

theorem scale_pos (n : Int) : 0 < shiftScale n :=
  Int.natCast_pos.mpr (Nat.pow_pos (by decide))

theorem checkInt_some {k z v} : checkInt k z = some v ↔ z = v ∧ InRange k z := by
  simp [checkInt, InRange, leZ, zadd]
  exact ⟨fun ⟨l, h, e⟩ => ⟨e, l, h⟩, fun ⟨e, l, h⟩ => ⟨l, h, e⟩⟩

theorem readDeclared_self k z : readDeclared k (k, z) = checkInt k z := by
  simp [readDeclared, sameN, declKind, declValue]

theorem convert_range k z : InRange k (convertInt k z) := by
  have h : 0 < span k := by cases k <;> decide
  have lo := Int.fmod_nonneg_of_pos (z - lowerBound k) h
  have hi := Int.fmod_lt_of_pos (z - lowerBound k) h
  refine ⟨Int.le_add_of_nonneg_left lo, ?_⟩
  rw [Int.add_comm (lowerBound k)]
  exact Int.add_lt_add_right hi _

theorem finish_range {k x z} (h : finishInt k x = some z) : InRange k z := by
  cases k <;> first
    | exact (checkInt_some.mp h).1 ▸ (checkInt_some.mp h).2
    | cases Option.some.inj h; apply convert_range

theorem convert_preserves {k z} (h : InRange k z) : convertInt k z = z := by
  obtain ⟨lo, hi⟩ := h
  unfold convertInt zsub zadd zmod
  rw [Int.fmod_eq_of_lt (by omega) (by omega)]
  omega

theorem convert_idem (k : IntKind) (z : Int) : convertInt k (convertInt k z) = convertInt k z :=
  convert_preserves (convert_range k z)

theorem promotion_value {k z} (h : InRange k z) : convertInt (promoteInt k) z = z := by
  apply convert_preserves
  cases k <;> simp_all [InRange, promoteInt, lowerBound, span] <;> omega

def kindOfNumber (n : Nat) : IntKind :=
  match n with | 0 => s8 | 1 => u8 | 2 => s16 | 3 => u16
               | 4 => s32 | 5 => u32 | 6 => s64 | _ => u64
structure IntState where
  numeral : Option Nat
  operands : List IntTree
open IntState
@[match_pattern] private abbrev intState := IntState.mk
def currentNumber (s : IntState) : Nat := match numeral s with | Some n => n | None => 0
def addDigit (s : IntState) (bit : Nat) : IntState :=
  intState (Some (2 * currentNumber s + bit)) (operands s)
private abbrev group (n : Nat) := n / 8
private abbrev member (n : Nat) := n % 8
def unaryTop (s : IntState) (make : IntTree → IntTree) : Option IntState :=
  match numeral s, operands s with
  | None, a :: rest => Some (intState None (make a :: rest)) | _, _ => None
def castTop (s : IntState) (k : IntKind) : Option IntState := unaryTop s (intCast k)
def readIntOp (s : IntState) (g : Nat) (k : IntKind) : Option IntState :=
  match g with
  | 8 => Some (intState None (intLit k (toZ (currentNumber s)) :: operands s))
  | 9 => Some (intState None (intLit k (zsub (zneg 1) (toZ (currentNumber s))) :: operands s))
  | 10 => Some (intState None (intSlot k (currentNumber s) :: operands s))
  | 11 => castTop s k
  | _ => None
def binaryTop (s : IntState) (make : IntTree → IntTree → IntTree) : Option IntState :=
  match numeral s, operands s with
  | None, r :: l :: rest => Some (intState None (make l r :: rest)) | _, _ => None
def ringTop (s : IntState) (op : RingOp) : Option IntState := binaryTop s (intRing op)
def intStep (c : Nat) (s : IntState) : Option IntState :=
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
private abbrev byteCode := Char.toNat
private abbrev letters := String.toList
def intScan (w : List Char) (s : IntState) : Option IntState :=
  match w with
  | nil => Some s
  | c :: rest => bind1 (intScan rest) (intStep (byteCode c) s)
def decodeInt (w : String) : Option IntTree :=
  match intScan (letters w) (intState None nil) with
  | Some (intState None (t :: nil)) => Some t | _ => None
def intWordValue (lookup : Nat → Option (IntKind × Int)) (w : String) : Option Int :=
  bind1 (intMeaning lookup) (decodeInt w)

private def tag (g : Nat) (k : IntKind) := Char.ofNat (8 * g + kindNumber k)

private def RingOp.symbol : RingOp → Char
  | sumOp => '+' | differenceOp => '-' | productOp => '*'

private def DivOp.symbol : DivOp → Char
  | quotient => '/' | remainder => '%'

private def UnaryIntOp.symbol : UnaryIntOp → Char
  | opposite => 'n' | complement => '~' | logicalNot => '!'

private def BitOp.symbol : BitOp → Char
  | bitAnd => '&' | bitOr => '|' | bitXor => 'x'

private def CmpOp.symbol : CmpOp → Char
  | equalTo => '=' | differentFrom => 'd' | lessThan => '<' | atMost => 'l' | greaterThan => '>' | atLeast => 'g'

private def ShiftOp.symbol : ShiftOp → Char
  | shiftLeft => 's' | shiftRight => 'r'

def IntTree.chars : IntTree → List Char
  | .intLit k (.ofNat n) => Model.bits n ++ [tag 8 k]
  | .intLit k (.negSucc n) => Model.bits n ++ [tag 9 k]
  | .intSlot k i => Model.bits i ++ [tag 10 k]
  | .intCast k t => t.chars ++ [tag 11 k]
  | .intRing op l r => l.chars ++ r.chars ++ [op.symbol]
  | .intDiv op l r => l.chars ++ r.chars ++ [op.symbol]
  | .intUnary op a => a.chars ++ [op.symbol]
  | .intBit op l r => l.chars ++ r.chars ++ [op.symbol]
  | .intCompare op l r => l.chars ++ r.chars ++ [op.symbol]
  | .intShift op l r => l.chars ++ r.chars ++ [op.symbol]

def IntTree.word (t : IntTree) := String.ofList t.chars

theorem IntTree.word_ascii (t : IntTree) : t.word.toList.all (fun c => decide (c.toNat < 128)) = true := by
  rw [IntTree.word, String.toList_ofList]
  induction t with
  | intLit k z => cases z <;> rw [IntTree.chars, List.all_append, Model.bits_ascii] <;> cases k <;> rfl
  | intSlot k i => rw [IntTree.chars, List.all_append, Model.bits_ascii]; cases k <;> rfl
  | intCast k t ih | intUnary k t ih => rw [IntTree.chars, List.all_append, ih]; cases k <;> rfl
  | intRing op l r hl hr | intDiv op l r hl hr | intBit op l r hl hr | intCompare op l r hl hr | intShift op l r hl hr =>
    rw [IntTree.chars, List.all_append, List.all_append, hl, hr]; cases op <;> rfl

private theorem scan_append (a b : List Char) (s : IntState) :
    intScan (a ++ b) s = (intScan a s).bind (intScan b) := by
  induction a generalizing s with
  | nil => rfl
  | cons c cs ih =>
    simp only [List.cons_append, intScan, bind1]
    cases intStep c.toNat s <;> simp [ih]

private theorem scan_bits (n : Nat) (stack : List IntTree) :
    intScan (Model.bits n) ⟨none, stack⟩ = some ⟨if n = 0 then none else some n, stack⟩ :=
  Model.scanBits intScan (fun p => ⟨p, stack⟩) (fun _ => rfl) scan_append
    (fun prev bit => by cases bit <;> cases prev <;> rfl) n

private theorem scan_chars (t : IntTree) (stack : List IntTree) :
    intScan t.chars ⟨none, stack⟩ = some ⟨none, t :: stack⟩ := by
  induction t generalizing stack with
  | intSlot k i =>
    rw [IntTree.chars, scan_append, scan_bits]
    by_cases h : i = 0 <;> simp only [h, if_pos, if_false] <;> cases k <;> rfl
  | intLit k z =>
    cases z with
    | ofNat n | negSucc n =>
      rw [IntTree.chars, scan_append, scan_bits]
      by_cases h : n = 0 <;> simp only [h, if_pos, if_false] <;> cases k <;> first
      | rfl
      | change some (IntState.mk none (intLit _ ((-1 : Int) - n) :: stack)) = _
        rw [show (-1 : Int) - n = Int.negSucc n by omega] <;> rfl
  | intCast k t ih | intUnary k t ih => rw [IntTree.chars, scan_append, ih]; cases k <;> rfl
  | intRing op l r hl hr | intDiv op l r hl hr | intBit op l r hl hr | intCompare op l r hl hr | intShift op l r hl hr =>
    rw [IntTree.chars, scan_append, scan_append, hl]
    simp only [Option.bind_some, hr]
    cases op <;> rfl

theorem decode_word (t : IntTree) : decodeInt t.word = some t := by
  simp [decodeInt, IntTree.word, scan_chars, letters]

theorem word_injective {a b : IntTree} (h : a.word = b.word) : a = b := by
  simpa [decode_word] using congrArg decodeInt h

end LeanC.Clight.IntegerModel

namespace LeanC.Clight.Model.Tree
open LeanC.Clight.IntegerModel

/-- Embed the small arithmetic syntax in the fixed-width integer syntax.
Preserve the original casts, including implicit promotion in byte addition.
Only explicit source casts become intCast nodes. -/
def toInteger : Tree → IntTree
  | .slot i => .intSlot .s32 i
  | .literal x => .intLit .s32 x
  | .byteSlot i => .intSlot .u8 i
  | .byteLiteral n => .intLit .u8 n
  | .promote a => .intCast .s32 a.toInteger
  | .narrow a => .intCast .u8 a.toInteger
  | .neg a => .intUnary .opposite a.toInteger
  | .binary op a b =>
    let l := a.toInteger
    let r := b.toInteger
    match op with
    | .plusOp => .intRing .sumOp l r
    | .minusOp => .intRing .differenceOp l r
    | .timesOp => .intRing .productOp l r
    | .quotOp => .intDiv .quotient l r
    | .remOp => .intDiv .remainder l r

theorem toInteger_kind (t : Tree) :
    integerKind t.toInteger = (match resultKind t with
      | .signedInt => IntKind.s32
      | .unsignedByte => .u8) := by
  induction t with
  | neg a ih =>
    rw [toInteger, integerKind, ih]
    cases resultKind a <;> rfl
  | binary op a b ia ib =>
    cases op <;> simp only [toInteger, integerKind, ia, ib] <;>
      cases resultKind a <;> cases resultKind b <;> rfl
  | _ => rfl

end LeanC.Clight.Model.Tree
