import LeanC.Clight.CompositeDeclarations

namespace LeanC.Clight
open IntegerModel FloatModel ScalarModel ObjectModel

namespace ObjectModel
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev toZ := Int.ofNat
private abbrev both := Bool.and
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev zeroZ (a : Int) := decide (a = 0)
private abbrev zadd := Int.add
private abbrev zsub := Int.sub
private abbrev zneg := Int.neg
open Model (floorDiv zmod)
open NativeMember PlainMember ScalarKind
inductive FieldRead where
  | plainRead (k : ScalarKind)
  | sliceRead (k : IntKind) (w : Nat)
open FieldRead

def fieldReadOf (m : NativeMember) : Option FieldRead :=
  match m with
  | scalarField (plainMember k false) => Some (plainRead k)
  | bitField k w false false => if bitWidthOK k w false then Some (sliceRead k w) else None
  | _ => None
def resultOfRead (r : FieldRead) : ScalarKind :=
  match r with | plainRead k => k | sliceRead k w => scalarInt (bitResultKind k w)
def windowBase (signed : Bool) (w : Int) : Int :=
  if signed then zneg (shiftScale (zsub w 1)) else 0
def windowValue (signed : Bool) (w x : Int) : Int :=
  zadd (zmod (zsub x (windowBase signed w)) (shiftScale w)) (windowBase signed w)
def sliceInputOK (k : IntKind) (w : Nat) (pos raw : Int) : Bool :=
  both (bitWidthOK k w false) (both (leZ 0 pos) (both (leZ (zadd pos (toZ w)) (width k))
    (both (leZ 0 raw) (lessZ raw (span k)))))
def readFieldValue (r : FieldRead) (pos raw : Int) : Option Int :=
  match r with
  | plainRead (scalarInt k) => if zeroZ pos then checkInt k raw else None
  | plainRead (scalarFloat f) => if zeroZ pos then checkInt (floatBitsKind f) raw else None
  | sliceRead k w => if sliceInputOK k w pos raw then
      Some (windowValue (lessZ (lowerBound k) 0) (toZ w) (floorDiv raw (shiftScale pos))) else None

/-- A scalar carries an initialized value; a packed field carries the unsigned
    bits of its storage unit and its checked position within that unit. -/
def FieldRead.Admits (r : FieldRead) (pos raw : Int) : Prop :=
  match r with
  | plainRead (.scalarInt k) => pos = 0 ∧ InRange k raw
  | plainRead (.scalarFloat f) => pos = 0 ∧ InRange (floatBitsKind f) raw
  | sliceRead k w => width k ≤ 32 ∧ 0 < w ∧ 0 ≤ pos ∧ pos + w ≤ width k ∧ 0 ≤ raw ∧ raw < span k

private theorem sliceInputOK_iff (k : IntKind) (w : Nat) (pos raw : Int) :
    sliceInputOK k w pos raw = true ↔ (sliceRead k w).Admits pos raw := by
  have carrier : bitCarrierOK k = true ↔ width k ≤ 32 := by cases k <;> decide
  have widthOK : bitWidthOK k w false = true ↔ width k ≤ 32 ∧ (w : Int) ≤ width k ∧ 0 < (w : Int) := by
    change (bitCarrierOK k && (decide ((w : Int) ≤ width k) && (false || decide (0 < (w : Int))))) = true ↔ _
    simp only [Bool.and_eq_true, Bool.false_or, decide_eq_true_eq, carrier]
  change (bitWidthOK k w false && (decide (0 ≤ pos) && (decide (pos + (w : Int) ≤ width k) &&
    (decide (0 ≤ raw) && decide (raw < span k))))) = true ↔ _
  simp only [Bool.and_eq_true, decide_eq_true_eq, widthOK, FieldRead.Admits]
  omega

theorem readFieldValue_domain (r : FieldRead) (pos raw : Int) :
    (∃ z, readFieldValue r pos raw = some z) ↔ r.Admits pos raw := by
  cases r with
  | plainRead k =>
    cases k <;> by_cases h : pos = 0 <;>
      simp [readFieldValue, FieldRead.Admits, zeroZ, h, checkInt_some]
  | sliceRead k w =>
    by_cases h : sliceInputOK k w pos raw = true <;>
      simp [readFieldValue, ← sliceInputOK_iff, h]

end ObjectModel

/-- A read description for an original field expression. The final constructor's
    declared member fixes its carrier and width even when its result has a different type. -/
inductive FieldReadOf {Γ : Type u} [CContext Γ] : {α : Type} → [IsCType α] → CExpr Γ α → Type 1 where
  | field {S α : Type} [IsCType S] [IsCType α] [CFieldTypes S] (base : CExpr Γ S) (idx : Nat)
      (member : Type) [decl : MemberEncoding member] [HasStructField S idx member] [CFieldResult member α]
      (read : FieldRead) (admitted : fieldReadOf decl.spec = some read := by rfl) :
      FieldReadOf (.field base idx member : CExpr Γ α)

namespace FieldReadOf
variable {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {e : CExpr Γ α}

def read : FieldReadOf e → FieldRead
  | @field _ _ _ _ _ _ _ _ _ _ _ _ _ r _ => r

def memberWord : FieldReadOf e → String × String
  | @field _ _ _ _ _ _ _ _ _ _ decl _ _ _ _ => decl.word

theorem describes (r : FieldReadOf e) :
    ∃ m, decodeMemberPair r.memberWord = some m ∧ fieldReadOf m = some r.read := by
  cases r with
  | @field _ _ _ _ _ _ _ _ d _ _ _ h => exact ⟨d.spec, d.word_decodes, h⟩

def value (r : FieldReadOf e) (pos raw : Int) := readFieldValue r.read pos raw
end FieldReadOf

end LeanC.Clight

namespace LeanC.Clight
open ObjectModel

structure FieldReadRequest extends FieldRequest where
  memberWord : String × String

namespace FieldReadOf

private theorem hasPath {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef Γ S} {e : CExpr Γ α} {path : List Nat} (p : LocalSelection base e path)
    (r : FieldReadOf e) : path ≠ [] := by
  cases p with
  | here => cases r
  | field => simp

def fromStruct {fields : List Type} {tag : Nat} (decl : CStructType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [MemberEncoding α]
    {base : CVarRef Γ (qualifiedAggregate (CStructType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (r : FieldReadOf e) : Option FieldReadRequest :=
  (p.fromStruct decl vol).map fun req => ⟨req, r.memberWord⟩

def fromUnion {fields : List Type} {tag : Nat} (decl : CUnionType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [MemberEncoding α]
    {base : CVarRef Γ (qualifiedAggregate (CUnionType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (r : FieldReadOf e) : Option FieldReadRequest :=
  (p.fromUnion decl vol).map fun req => ⟨req, r.memberWord⟩

/-- A request preserves the path produced by the existing selector and identifies
    the declaration used by the final field constructor. -/
def Describes {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {e : CExpr Γ α}
    (r : FieldReadOf e) (selection : Option FieldRequest) (q : FieldReadRequest) :=
  selection = some q.toFieldRequest ∧ (decodeMemberPair q.memberWord).bind fieldReadOf = some r.read

private theorem append_exact {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {e : CExpr Γ α}
    (r : FieldReadOf e) (q : FieldRequest) :
    r.Describes (some q) ⟨q, r.memberWord⟩ := by
  obtain ⟨m, M, V⟩ := r.describes
  exact ⟨rfl, by dsimp; rw [M]; exact V⟩

theorem fromStruct_exact {fields : List Type} {tag : Nat} (decl : CStructType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [MemberEncoding α]
    {base : CVarRef Γ (qualifiedAggregate (CStructType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (r : FieldReadOf e) :
    ∃ q, r.fromStruct decl vol p = some q ∧ r.Describes (p.fromStruct decl vol) q := by
  obtain ⟨q, Good, _⟩ := p.fromStruct_exact decl vol (hasPath p r)
  refine ⟨⟨q, r.memberWord⟩, ?_, ?_⟩
  · simp [fromStruct, Good]
  · rw [Good]; exact append_exact r q

theorem fromUnion_exact {fields : List Type} {tag : Nat} (decl : CUnionType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [MemberEncoding α]
    {base : CVarRef Γ (qualifiedAggregate (CUnionType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (r : FieldReadOf e) :
    ∃ q, r.fromUnion decl vol p = some q ∧ r.Describes (p.fromUnion decl vol) q := by
  obtain ⟨q, Good, _⟩ := p.fromUnion_exact decl vol (hasPath p r)
  refine ⟨⟨q, r.memberWord⟩, ?_, ?_⟩
  · simp [fromUnion, Good]
  · rw [Good]; exact append_exact r q
end FieldReadOf
end LeanC.Clight
