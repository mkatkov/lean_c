import LeanC.Clight.Objects

namespace LeanC.Clight
open IntegerModel ScalarModel

namespace ObjectModel
open Model (bind1)
open IntTree IntKind ScalarKind List
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev both := Bool.and
private abbrev zmul := Int.mul
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev leZ (a b : Int) := decide (a ≤ b)

inductive StaticLiteralForm where | stringStorage | tableStorage (k : IntKind)
open StaticLiteralForm
def literalKind (form : StaticLiteralForm) : IntKind :=
  match form with | stringStorage => u8 | tableStorage k => k
def integerBytes (k : IntKind) : Int :=
  scalarObjectBytes (scalarInt k)
def readStaticValue (k : IntKind) (t : IntTree) : Option Int :=
  match t with
  | intLit src z => if sameN (kindNumber src) (kindNumber k) then checkInt k z else None
  | _ => None
def decodeStaticValue (k : IntKind) (w : String) : Option Int :=
  bind1 (readStaticValue k) (decodeInt w)
def decodeStaticValues (k : IntKind) (words : List String) : Option (List Int) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun z => bind1 (fun zs => Some (z :: zs)) (decodeStaticValues k rest)) (decodeStaticValue k w)
def terminateBytes (zs : List Int) := zs ++ [0]
def storageValues (form : StaticLiteralForm) (zs : List Int) : List Int :=
  match form with | stringStorage => terminateBytes zs | tableStorage _ => zs
def elementCount (zs : List Int) := (zs.length : Int)
def staticBytes (k : IntKind) (zs : List Int) : Int :=
  zmul (integerBytes k) (elementCount zs)
def fitsStatic (k : IntKind) (zs : List Int) : Bool :=
  both (lessZ 0 (elementCount zs)) (leZ (staticBytes k zs) 18446744073709551615)
def checkStorageValues (k : IntKind) (zs : List Int) : Option (List Int) :=
  if fitsStatic k zs then Some zs else None
def finishStorage (form : StaticLiteralForm) (zs : List Int) : Option (List Int) :=
  checkStorageValues (literalKind form) (storageValues form zs)
def decodeStorage (form : StaticLiteralForm) (words : List String) : Option (List Int) :=
  bind1 (finishStorage form) (decodeStaticValues (literalKind form) words)

def staticElementAt (zs : List Int) (i : Nat) := zs[i]?
def staticElement (form : StaticLiteralForm) (words : List String) (ref : String) : Option Int :=
  bind1 (fun zs => bind1 (staticElementAt zs) (decodeAddressIndex ref)) (decodeStorage form words)

def storageWords (k : IntKind) (zs : List Int) := zs.map (fun z => (IntTree.intLit k z).word)
theorem storageWords_decode (k : IntKind) (zs : List Int) (fits : ∀ z ∈ zs, InRange k z) :
    decodeStaticValues k (storageWords k zs) = some zs := by
  induction zs with
  | nil => rfl
  | cons z zs ih =>
    have head : decodeStaticValue k (IntTree.intLit k z).word = some z := by
      unfold decodeStaticValue; rw [decode_word]; simp only [Model.bind1, readStaticValue, sameN,
        decide_true, if_true]; exact checkInt_some.mpr ⟨rfl, fits z (.head _)⟩
    have tail := ih (fun z h => fits z (.tail _ h))
    change Model.bind1 _ (decodeStaticValue k _) = _
    rw [head]; change Model.bind1 _ (decodeStaticValues k (storageWords k zs)) = _
    rw [tail]; rfl
end ObjectModel

open ObjectModel

/-- Literal contents are independent of the symbol assigned at a particular occurrence. -/
inductive StaticLiteral where
  | string (s : String)
  | table (k : IntKind) {n : Nat} (elems : Vector Int n)
      (accepted : litFitsType (.tableLit k.size k.signed n elems rfl) = true)

namespace StaticLiteral
def form : StaticLiteral → StaticLiteralForm
  | .string _ => .stringStorage | .table k _ _ => .tableStorage k
def payload : StaticLiteral → List Int
  | .string s => s.toUTF8.data.toList.map (fun b => (b.toNat : Int))
  | .table _ elems _ => elems.toList
def values (s : StaticLiteral) := storageValues s.form s.payload
def words (s : StaticLiteral) := storageWords (literalKind s.form) s.payload

def type : StaticLiteral → Type
  | .string s => CGlobalStaticMemoryBlock (CCharType Unit) (stringExtent s)
  | .table k (n := n) _ _ => CGlobalStaticMemoryBlock (CIntType k.size k.signed) n
instance (s : StaticLiteral) : IsCType s.type := by cases s <;> unfold type <;> infer_instance

def literal : (s : StaticLiteral) → CLiteral s.type
  | .string s => .strLit s rfl
  | .table k elems _ => .tableLit k.size k.signed _ elems rfl

theorem accepted (s : StaticLiteral) : litFitsType s.literal = true := by
  cases s with | string _ => rfl | table _ _ h => exact h

theorem string_values (s : String) :
    (StaticLiteral.string s).values = (stringBytes s).map (fun b => (b.toNat : Int)) := by
  simp [values, storageValues, terminateBytes, payload, form, stringBytes]

theorem string_extent (s : String) :
    staticBytes .u8 (StaticLiteral.string s).values = (stringExtent s : Int) := by
  rw [string_values]
  change 1 * ((List.map _ (stringBytes s)).length : Int) = _
  simp [stringBytes_length]

theorem table_extent (k : IntKind) (elems : Vector Int n) (h) :
    staticBytes k (StaticLiteral.table k elems h).values = integerBytes k * (n : Int) := by
  change _ * (elems.toList.length : Int) = _
  simp

theorem payload_range (s : StaticLiteral) : ∀ z ∈ s.payload, InRange (literalKind s.form) z := by
  cases s with
  | string s =>
    intro z h; obtain ⟨b, _, rfl⟩ := List.mem_map.mp h
    exact ⟨Int.natCast_nonneg _, Int.ofNat_lt.mpr b.toFin.isLt⟩
  | table k elems h =>
    intro z mem
    simp only [litFitsType, Bool.and_eq_true] at h
    exact (integer_literal_range k z).mp (List.all_eq_true.mp h.2 z mem)

def element : StaticLiteral → IntegerDecl
  | .string _ => .character | .table k _ _ => .fixed k
def count : StaticLiteral → Nat
  | .string s => stringExtent s | .table _ (n := n) _ _ => n

theorem arrayType (s : StaticLiteral) : s.type = CGlobalStaticMemoryBlock s.element.type s.count := by
  cases s <;> rfl
theorem values_length (s : StaticLiteral) : s.values.length = s.count := by
  cases s with
  | string t => rw [string_values, List.length_map, stringBytes_length]; rfl
  | table _ elems _ => exact elems.length_toList

end StaticLiteral

structure CheckedStaticLiteral where
  source : StaticLiteral
  fits : fitsStatic (literalKind source.form) source.values = true

namespace CheckedStaticLiteral
def expr (s : CheckedStaticLiteral) (Γ : Type u) [CContext Γ] : CExpr Γ s.source.type :=
  .lit s.source.literal s.source.accepted

theorem word_correct (s : CheckedStaticLiteral) :
    decodeStorage s.source.form s.source.words = some s.source.values := by
  unfold decodeStorage StaticLiteral.words
  rw [storageWords_decode _ _ s.source.payload_range]
  change (if fitsStatic _ s.source.values then some s.source.values else none) = _
  rw [if_pos s.fits]

def indexExpr (s : CheckedStaticLiteral) (Γ : Type u) [CContext Γ] (i : Fin s.source.count) :
    CExpr Γ s.source.element.type := .index (s.expr Γ) s.source.arrayType i

def indexWord (i : Nat) := (IntTree.intSlot .u8 i).word

theorem index_correct (s : CheckedStaticLiteral) (i : Fin s.source.count) :
    staticElement s.source.form s.source.words (indexWord i.val) =
      some (s.source.values[i.val]'(by rw [s.source.values_length]; exact i.isLt)) := by
  have idx : decodeAddressIndex (indexWord i.val) = some i.val := by
    unfold decodeAddressIndex indexWord; rw [decode_word]; rfl
  simp only [staticElement, s.word_correct, Model.bind1, idx, staticElementAt]
  exact List.getElem?_eq_getElem _
end CheckedStaticLiteral
end LeanC.Clight
