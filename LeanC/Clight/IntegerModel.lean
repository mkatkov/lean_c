import LeanC.Clight.Shared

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

def span (k : IntKind) : Int := integer_shared% "span"
def lowerBound (k : IntKind) : Int := integer_shared% "lowerBound"
def convertInt (k : IntKind) (z : Int) : Int := integer_shared% "convertInt"
def promoteInt (k : IntKind) : IntKind := integer_shared% "promoteInt"
def commonInt (a b : IntKind) : IntKind := integer_shared% "commonInt"

inductive RingOp where | sumOp | differenceOp | productOp
open RingOp
private abbrev zmul (x y : Int) := x * y
def ringValue (op : RingOp) (x y : Int) : Int := integer_shared% "ringValue"

inductive DivOp where | quotient | remainder
open DivOp
private abbrev zquot := Int.tdiv
private abbrev zrem := Int.tmod
private abbrev zeroZ (z : Int) := decide (z = 0)
private abbrev sameZ (x y : Int) := decide (x = y)
private abbrev either := Bool.or
private abbrev both := Bool.and
def divValue (op : DivOp) (x y : Int) : Int := integer_shared% "divValue"
def invalidDiv (k : IntKind) (x y : Int) : Bool := integer_shared% "invalidDiv"
def divideValues (op : DivOp) (k : IntKind) (x y : Int) : Option Int := integer_shared% "divideValues"
def divisionAt (op : DivOp) (k : IntKind) (x y : Int) : Option Int := integer_shared% "divisionAt"

inductive UnaryIntOp where | opposite | complement | logicalNot
open UnaryIntOp
def unaryResultKind (op : UnaryIntOp) (k : IntKind) : IntKind := integer_shared% "unaryResultKind"
def truthInt (b : Bool) : Int := integer_shared% "truthInt"
def complementValue (x : Int) : Int := integer_shared% "complementValue"

inductive BitOp where | bitAnd | bitOr | bitXor
open BitOp
private abbrev naturalBits := Int.toNat
private abbrev andBits := Nat.land
private abbrev orBits := Nat.lor
private abbrev xorBits := Nat.xor
def bitValue (op : BitOp) (x y : Nat) : Nat := integer_shared% "bitValue"
def unsignedBits (k : IntKind) (x : Int) : Nat := integer_shared% "unsignedBits"
def bitAt (op : BitOp) (k : IntKind) (x y : Int) : Int := integer_shared% "bitAt"

inductive CmpOp where | equalTo | differentFrom | lessThan | atMost | greaterThan | atLeast
open CmpOp
private abbrev lessZ (x y : Int) := decide (x < y)
private abbrev boolNot := Bool.not
def compareValues (op : CmpOp) (x y : Int) : Bool := integer_shared% "compareValues"
def compareAt (op : CmpOp) (k : IntKind) (x y : Int) : Int := integer_shared% "compareAt"

inductive ShiftOp where | shiftLeft | shiftRight
  deriving DecidableEq
open ShiftOp
def width (k : IntKind) : Int := integer_shared% "width"
private abbrev powerTwo (n : Nat) : Nat := 2 ^ n
def floorPair (x y q r : Int) : Bool := integer_shared% "floorPair"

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

def shiftScale (n : Int) : Int := integer_shared% "shiftScale"
def countOK (k : IntKind) (n : Int) : Bool := integer_shared% "countOK"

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

def integerKind (t : IntTree) : IntKind := integer_shared% "integerKind"
def checkInt (k : IntKind) (z : Int) : Option Int := integer_shared% "checkInt"
def finishInt (k : IntKind) (z : Int) : Option Int := integer_shared% "finishInt"
def unaryAt (op : UnaryIntOp) (k : IntKind) (x : Int) : Option Int := integer_shared% "unaryAt"
def shiftValues (op : ShiftOp) (k : IntKind) (x n : Int) : Option Int := integer_shared% "shiftValues"
def shiftAt (op : ShiftOp) (k : IntKind) (x n : Int) : Option Int := integer_shared% "shiftAt"
def ringAt (op : RingOp) (k : IntKind) (x y : Int) : Option Int := integer_shared% "ringAt"
def kindNumber (k : IntKind) : Nat := integer_shared% "kindNumber"
theorem invalidDiv_false {k x y} : invalidDiv k x y = false ↔
    y ≠ 0 ∧ (x = lowerBound k → y ≠ -1) := by
  simp [invalidDiv, either, both, zeroZ, sameZ, zneg]

def readDeclared (k : IntKind) (entry : IntKind × Int) : Option Int := integer_shared% "readDeclared"
def intMeaning (lookup : Nat → Option (IntKind × Int)) (t : IntTree) : Option Int :=
  integer_shared% "intMeaning"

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
  cases k <;> simp_all [InRange, promoteInt, lowerBound, span, zneg] <;> omega

def kindOfNumber (n : Nat) : IntKind := integer_shared% "kindOfNumber"
structure IntState where
  numeral : Option Nat
  operands : List IntTree
open IntState
@[match_pattern] private abbrev intState := IntState.mk
def currentNumber (s : IntState) : Nat := integer_shared% "currentNumber"
def addDigit (s : IntState) (bit : Nat) : IntState := integer_shared% "addDigit"
private abbrev group (n : Nat) := n / 8
private abbrev member (n : Nat) := n % 8
def unaryTop (s : IntState) (make : IntTree → IntTree) : Option IntState := integer_shared% "unaryTop"
def castTop (s : IntState) (k : IntKind) : Option IntState := integer_shared% "castTop"
def readIntOp (s : IntState) (g : Nat) (k : IntKind) : Option IntState := integer_shared% "readIntOp"
def binaryTop (s : IntState) (make : IntTree → IntTree → IntTree) : Option IntState := integer_shared% "binaryTop"
def ringTop (s : IntState) (op : RingOp) : Option IntState := integer_shared% "ringTop"
def intStep (c : Nat) (s : IntState) : Option IntState := integer_shared% "intStep"
private abbrev byteCode := Char.toNat
private abbrev letters := String.toList
def intScan (w : List Char) (s : IntState) : Option IntState := integer_shared% "intScan"
def decodeInt (w : String) : Option IntTree := integer_shared% "decodeInt"
def intWordValue (lookup : Nat → Option (IntKind × Int)) (w : String) : Option Int :=
  integer_shared% "intWordValue"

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
