import LeanC.Verification

namespace TestAllocation
open LeanC

inductive Element where | byte | word | incomplete
  deriving DecidableEq, Repr

def target : CAllocationTarget Element where
  sizeMax := 16
  layout
    | .byte => some ⟨1, 1, by decide, by decide, by decide⟩
    | .word => some ⟨4, 4, by decide, by decide, by decide⟩
    | .incomplete => none

def initial := CHeap.empty target
def accept : CAllocatorReply := fun _ _ => true
def decline : CAllocatorReply := fun _ _ => false

def literal (v : Int) (fits : intFits .I32 true v = true) : CExpr DraftCtx CInt32Type :=
  .lit (.intLit .I32 true v rfl) fits

def count : CExpr DraftCtx CInt32Type := CExpr.binop CMulOp.mul (literal 2 rfl) (literal 2 rfl)
def selector : CExpr DraftCtx CInt32Type := CExpr.binop CSubOp.sub (literal 3 rfl) (literal 2 rfl)

example : evalI32? selector = some 1 := rfl
example : evalI32? count = some 4 := rfl
example : evalI32? (.unop CNegOp.neg (literal (-1) rfl)) = some 1 := rfl
example : evalI32? (.binop CDivOp.div (literal 7 rfl) (literal (-2) rfl)) = some (-3) := rfl
example : evalI32? (.binop CModOp.mod (literal 7 rfl) (literal (-2) rfl)) = some 1 := rfl

def selectElement (tag : Int) : Element := if tag = 1 then .word else .byte

def computed := evaluatedI32Request selectElement initial (selector := selector) (count := count)
  (I32Evaluates.sub (.literal rfl) (.literal rfl) rfl)
  (I32Evaluates.mul (.literal rfl) (.literal rfl) rfl)

-- This allocator accepts exactly the bytes and alignment computed from both expressions.
def firstAllocation := computed.allocate .fresh (fun bytes alignment => bytes == 16 && alignment == 4)
def word4 : CAllocationRequest Element := ⟨.word, 4⟩
def byte2 : CAllocationRequest Element := ⟨.byte, 2⟩
example : firstAllocation.1.lookup 0 = some word4 := rfl
example : firstAllocation.2.block?.isSome = true := rfl
def original : CDynamicMemoryBlock firstAllocation.1 word4 := firstAllocation.2.block?.get (by decide)

example : (original.atIndex? 3).isSome = true := rfl
example : (original.atIndex? 4).isSome = false := rfl
example : (original.atIndex? (-1)).isSome = false := rfl

-- The same count can select a different layout and byte extent.
def computedBytes := evaluatedI32Request selectElement initial
  (selector := literal 0 rfl) (count := count) (.literal rfl)
  (I32Evaluates.mul (.literal rfl) (.literal rfl) rfl)
example : (computedBytes.allocate .fresh (fun bytes align => bytes == 4 && align == 1)).1.lookup 0 =
    some ⟨.byte, 4⟩ := rfl

-- A generic evaluator may have changed the heap before producing its request.
private def headerEval (_ : Unit) (_ : Unit) (before : CHeap target)
    (req : CAllocationRequest Element) (ready : CHeap target) : Prop :=
  req = byte2 ∧ ready = (before.allocate .fresh word4 accept).1

example : let header : CEvaluatedAllocation target headerEval () () initial :=
              ⟨byte2, _, rfl, rfl⟩
          (header.allocate .fresh accept).1.lookup 1 = some byte2 := rfl

def second := firstAllocation.1.allocate .fresh ⟨.word, 2⟩ accept
def shorter := second.2.block?.get (by decide)
def longer : CDynamicMemoryBlock second.1 word4 :=
  ⟨original.id, second.2.preserves_other original trivial⟩
example : shorter.id ≠ longer.id := by decide
example : (shorter.atIndex? 2).isSome = false ∧ (longer.atIndex? 2).isSome = true := by decide

def resized := second.1.allocate (.resize longer) byte2 accept
example : resized.1.lookup longer.id = none := rfl
example : resized.1.lookup shorter.id = some ⟨.word, 2⟩ := rfl
example : resized.1.lookup 2 = some byte2 := rfl
def replacement := resized.2.block?.get (by decide)
def released := resized.1.free replacement
example : released.lookup replacement.id = none := rfl
example : ¬ ∃ b : CDynamicMemoryBlock released byte2, b.id = replacement.id := by
  rintro ⟨b, same⟩
  have live := b.live
  rw [same] at live
  change none = some byte2 at live
  contradiction
example : (released.allocate .fresh byte2 accept).1.lookup replacement.id = none := rfl

-- Every unsuccessful resize preserves the old generation; zero is a no-op.
example : (firstAllocation.1.allocate (.resize original) byte2 decline).1 = firstAllocation.1 := rfl
example : (firstAllocation.1.allocate (.resize original) ⟨.word, 0⟩ accept).1 = firstAllocation.1 := rfl
example : (firstAllocation.1.allocate (.resize original) ⟨.word, 5⟩ accept).1 = firstAllocation.1 := rfl
example : (initial.allocate .fresh ⟨.byte, -1⟩ accept).2.block? = none := rfl
example : (initial.allocate .fresh ⟨.incomplete, 1⟩ accept).2.block? = none := rfl
example : (initial.allocate .fresh byte2 decline).1 = initial := rfl

/-- An overflowing intermediate or undefined division has no arithmetic derivation. -/
theorem no_value_when_rejected {e : CExpr DraftCtx CInt32Type} (h : evalI32? e = none) :
    ¬ ∃ v, I32Evaluates e v := by
  rintro ⟨v, evaluated⟩
  rw [evaluated.agrees] at h
  contradiction

example : ¬ ∃ v, I32Evaluates (.binop CAddOp.add (literal 2147483647 rfl) (literal 1 rfl)) v :=
  no_value_when_rejected rfl
example : ¬ ∃ v, I32Evaluates (.binop CDivOp.div (literal 1 rfl) (literal 0 rfl)) v :=
  no_value_when_rejected rfl
example : ¬ ∃ v, I32Evaluates (.binop CModOp.mod (literal (-2147483648) rfl) (literal (-1) rfl)) v :=
  no_value_when_rejected rfl

def test : IO UInt32 := do
  if replacement.id == 2 && released.nextId == 3 && (longer.atIndex? 3).isSome then
    IO.println "Checked computed allocation, resize, release and generation bounds."
    return 0
  return 1

end TestAllocation
