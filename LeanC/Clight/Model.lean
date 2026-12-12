import LeanC.Verification

namespace LeanC.Clight.Model

inductive Op where | plusOp | minusOp | timesOp | quotOp | remOp
inductive Kind where | signedInt | unsignedByte
inductive Tree where
  | slot (index : Nat)
  | literal (value : Int)
  | neg (operand : Tree)
  | binary (op : Op) (left right : Tree)
  | byteSlot (index : Nat)
  | byteLiteral (magnitude : Nat)
  | narrow (operand : Tree)
  | promote (operand : Tree)
open Op Tree Kind

open List

/- Interpret the shared models' Rocq `Z.div` and `Z.modulo` with floor
division, including negative divisors. The source C operators use tdiv/tmod. -/
abbrev floorDiv := Int.fdiv
abbrev zmod := Int.fmod

private abbrev leZ (x y : Int) := decide (x ≤ y)
private abbrev zeroZ (z : Int) := decide (z = 0)
private abbrev both := Bool.and

def checked (z : Int) : Option Int :=
  if both (leZ (Int.neg 2147483648) z) (leZ z 2147483647) then some z else none
theorem checked_eq (z : Int) : checked z = checkedI32 z := by
  change (if (decide (-2147483648 ≤ z) && decide (z ≤ 2147483647)) then some z else none) =
    (if decide (-2147483648 ≤ z ∧ z ≤ 2147483647) then some z else none)
  simp

def bind1 (f : α → Option β) (x : Option α) : Option β := match x with | some v => f v | none => none
def bind2 (f : α → α → Option β) (x y : Option α) : Option β :=
  match x, y with | some l, some r => f l r | _, _ => none
def division (x y result : Int) : Option Int :=
  if zeroZ y then none else bind1 (fun _ => checked result) (checked (Int.tdiv x y))
theorem division_eq (x y result : Int) : division x y result =
    (if y = 0 then none else (checkedI32 (x.tdiv y)).bind fun _ => checkedI32 result) := by
  by_cases d : y = 0 <;> simp [division, zeroZ, d, checked_eq]
  cases checkedI32 (x.tdiv y) <;> rfl

def chooseOp (op : Op) (a s m q r : α) : α :=
  match op with | plusOp => a | minusOp => s | timesOp => m | quotOp => q | remOp => r
def applyOp (op : Op) (x y : Int) : Option Int :=
  chooseOp op (checked (Int.add x y)) (checked (Int.sub x y)) (checked (Int.mul x y))
              (division x y (Int.tdiv x y)) (division x y (Int.tmod x y))
def checkedNeg (z : Int) := checked (Int.neg z)
def checkedByte (z : Int) : Option Int := if both (leZ 0 z) (leZ z 255) then some z else none
def byteValue (z : Int) : Int := zmod z 256
def resultKind (t : Tree) : Kind :=
  match t with
  | byteSlot _ => unsignedByte | byteLiteral _ => unsignedByte | narrow _ => unsignedByte
  | _ => signedInt
def meaning (lookup : Nat → Option Int) (t : Tree) : Option Int :=
  match t with
  | slot i => bind1 checked (lookup i) | literal z => checked z
  | neg a => bind1 checkedNeg (meaning lookup a)
  | binary op l r => bind2 (applyOp op) (meaning lookup l) (meaning lookup r)
  | byteSlot i => bind1 checkedByte (lookup i) | byteLiteral n => checkedByte (Int.ofNat n)
  | narrow a => bind1 (fun z => some (byteValue z)) (meaning lookup a)
  | promote a => meaning lookup a

theorem checkedByte_eq (z : Int) :
    checkedByte z = (if 0 ≤ z ∧ z ≤ 255 then some z else none) := by
  simp [checkedByte, leZ, both]

structure State where
  digits : Option Nat
  stack : List Tree
open State

def magnitude (s : State) : Nat := match digits s with | some n => n | none => 0
def digit (bit : Nat) (s : State) : Option State :=
  some (State.mk (some (2 * magnitude s + bit)) (stack s))
def push (leaf : Nat → Tree) (s : State) : Option State := some (State.mk none (leaf (magnitude s) :: stack s))
def positiveLit (n : Nat) : Tree := literal (Int.ofNat n)
def negativeLit (n : Nat) : Tree := literal (Int.sub (Int.neg 1) (Int.ofNat n))
def unary (operation : Tree → Tree) (s : State) : Option State :=
  match digits s, stack s with
  | none, t :: rest => some (State.mk none (operation t :: rest)) | _, _ => none
def pairOp (op : Op) (s : State) : Option State :=
  match digits s, stack s with
  | none, r :: l :: rest => some (State.mk none (binary op l r :: rest)) | _, _ => none
def wireStep (c : Nat) (s : State) : Option State :=
  match c with
  | 48 => digit 0 s | 49 => digit 1 s
  | 118 => push slot s | 105 => push positiveLit s | 106 => push negativeLit s
  | 126 => unary neg s
  | 98 => push byteSlot s | 117 => push byteLiteral s
  | 110 => unary narrow s | 112 => unary promote s
  | 43 => pairOp plusOp s | 45 => pairOp minusOp s | 42 => pairOp timesOp s
  | 47 => pairOp quotOp s | 37 => pairOp remOp s
  | _ => none

def scan (w : List Char) (s : State) : Option State :=
  match w with
  | nil => some s
  | c :: rest => bind1 (scan rest) (wireStep (c.toNat) s)
def decode (w : String) : Option Tree :=
  match scan (w.toList) (State.mk none nil) with
  | some (State.mk none (t :: nil)) => some t | _ => none

def wordValue (lookup : Nat → Option Int) (w : String) : Option Int := bind1 (meaning lookup) (decode w)

private def bitDigits : Nat → Nat → List Char
  | 0, _ => []
  | fuel + 1, n =>
    if n = 0 then [] else bitDigits fuel (n / 2) ++ [if n % 2 = 0 then '0' else '1']

def bits (n : Nat) := bitDigits n n

def Op.symbol : Op → Char
  | .plusOp => '+' | .minusOp => '-' | .timesOp => '*' | .quotOp => '/' | .remOp => '%'

def Tree.chars : Tree → List Char
  | .slot i => bits i ++ ['v']
  | .literal (.ofNat n) => bits n ++ ['i']
  | .literal (.negSucc n) => bits n ++ ['j']
  | .byteSlot i => bits i ++ ['b']
  | .byteLiteral n => bits n ++ ['u']
  | .narrow t => t.chars ++ ['n']
  | .promote t => t.chars ++ ['p']
  | .neg t => t.chars ++ ['~']
  | .binary op l r => l.chars ++ r.chars ++ [op.symbol]

def Tree.word (t : Tree) := String.ofList t.chars

private theorem bitDigits_ascii (fuel n : Nat) : (bitDigits fuel n).all (fun c => decide (c.toNat < 128)) = true := by
  induction fuel generalizing n with
  | zero => rfl
  | succ k ih =>
    rw [bitDigits]
    split
    · rfl
    · rw [List.all_append, ih]
      split <;> rfl

private theorem word_toList (t : Tree) : t.word.toList = t.chars := by
  exact String.toList_ofList

/-- Every character at the interchange boundary fits in one ASCII byte. -/
theorem Tree.word_ascii (t : Tree) : t.word.toList.all (fun c => decide (c.toNat < 128)) = true := by
  rw [word_toList]
  induction t with
  | slot i | byteSlot i | byteLiteral i => rw [Tree.chars, List.all_append, bits, bitDigits_ascii]; rfl
  | literal z =>
    cases z <;> rw [Tree.chars, List.all_append, bits, bitDigits_ascii] <;> rfl
  | neg a ih | narrow a ih | promote a ih => rw [Tree.chars, List.all_append, ih]; rfl
  | binary op l r hl hr =>
    rw [Tree.chars, List.all_append, List.all_append, hl, hr]
    cases op <;> rfl

theorem bits_ascii (n : Nat) : (bits n).all (fun c => decide (c.toNat < 128)) = true :=
  bitDigits_ascii n n

private theorem scan_append (a b : List Char) (s : State) :
    scan (a ++ b) s = (scan a s).bind (scan b) := by
  induction a generalizing s with
  | nil => rfl
  | cons c cs ih =>
    simp only [List.cons_append, scan, bind1]
    cases wireStep c.toNat s <;> simp [ih]

/-- The two Clight interchange languages share the binary numeral encoder.
A scanner supplies its empty-run, concatenation and digit equations. -/
theorem scanBits {σ : Type} (run : List Char → σ → Option σ) (start : Option Nat → σ)
    (empty : ∀ s, run [] s = some s)
    (append : ∀ a b s, run (a ++ b) s = (run a s).bind (run b))
    (digit : ∀ prev (bit : Bool),
      run [if bit then '1' else '0'] (start prev) =
        some (start (some (2 * prev.getD 0 + bit.toNat)))) (n : Nat) :
    run (bits n) (start none) = some (start (if n = 0 then none else some n)) := by
  suffices enough : ∀ fuel n, n ≤ fuel →
      run (bitDigits fuel n) (start none) = some (start (if n = 0 then none else some n)) from
    enough n n (Nat.le_refl _)
  intro fuel
  induction fuel with
  | zero =>
    intro n h
    have : n = 0 := by omega
    subst n; exact empty _
  | succ k ih =>
    intro n h
    rw [bitDigits]
    by_cases nz : n = 0
    · subst n; exact empty _
    rw [if_neg nz, if_neg nz, append, ih (n / 2) (by omega)]
    have prev : (if n / 2 = 0 then none else some (n / 2)).getD 0 = n / 2 := by
      split <;> simp_all <;> omega
    by_cases even : n % 2 = 0
    · have d := digit (if n / 2 = 0 then none else some (n / 2)) false
      simp only [Bool.false_eq_true, if_false, Bool.toNat_false, Nat.add_zero, prev] at d
      rw [if_pos even, Option.bind_some, d, show 2 * (n / 2) = n by omega]
    · have d := digit (if n / 2 = 0 then none else some (n / 2)) true
      simp only [if_true, Bool.toNat_true, prev] at d
      rw [if_neg even, Option.bind_some, d, show 2 * (n / 2) + 1 = n by omega]

private theorem scan_bits (n : Nat) (stack : List Tree) :
    scan (bits n) ⟨none, stack⟩ = some ⟨if n = 0 then none else some n, stack⟩ :=
  scanBits scan (fun p => ⟨p, stack⟩) (fun _ => rfl) scan_append
    (fun prev bit => by cases bit <;> cases prev <;> rfl) n

private theorem scan_chars (t : Tree) (stack : List Tree) :
    scan t.chars ⟨none, stack⟩ = some ⟨none, t :: stack⟩ := by
  induction t generalizing stack with
  | slot i | byteSlot i | byteLiteral i =>
    rw [Tree.chars, scan_append, scan_bits]
    by_cases h : i = 0 <;> simp only [h, if_pos, if_false] <;> rfl
  | literal z =>
    cases z with
    | ofNat n | negSucc n =>
      rw [Tree.chars, scan_append, scan_bits]
      by_cases h : n = 0 <;> simp only [h, if_pos, if_false] <;> first
      | rfl
      | change some (State.mk none (literal ((-1 : Int) - n) :: stack)) = _
        rw [show (-1 : Int) - n = Int.negSucc n by omega]
  | neg t ih | narrow t ih | promote t ih =>
    rw [Tree.chars, scan_append, ih]; rfl
  | binary op l r ihl ihr =>
    rw [Tree.chars, scan_append, scan_append, ihl]
    simp only [Option.bind_some, ihr]
    cases op <;> rfl

/-- The public word identifies this exact constructor tree, including every
operand slot, signed literal and operand order. -/
theorem decode_word (t : Tree) : decode t.word = some t := by
  simp only [decode, word_toList, scan_chars]

theorem word_injective {l r : Tree} (same : l.word = r.word) : l = r := by
  have h := congrArg decode same
  simpa [decode_word] using h

end LeanC.Clight.Model
