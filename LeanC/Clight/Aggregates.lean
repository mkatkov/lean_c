import LeanC.Clight.Objects

namespace LeanC.Clight
open IntegerModel ScalarModel

namespace ObjectModel
open LeanC.Clight.Model (floorDiv zmod)
open Model (bind1)
open List
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev letters := String.toList
private abbrev byteCode := Char.toNat
private abbrev zadd := Int.add
private abbrev zsub := Int.sub
private abbrev zmul := Int.mul
private abbrev maxZ := @max Int _
private abbrev both := Bool.and
private abbrev either := Bool.or
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev zeroZ (a : Int) := decide (a = 0)

inductive PlainMember where | plainMember (k : ScalarKind) (vol : Bool)
open PlainMember
def memberKind (d : PlainMember) : ScalarKind :=
  match d with | plainMember k _ => k
def memberVolatile (d : PlainMember) : Bool :=
  match d with | plainMember _ v => v
def readMemberTag (role : Nat) (k : ScalarKind) : Option PlainMember :=
  if sameN role 70 then Some (plainMember k false) else
  if sameN role 86 then Some (plainMember k true) else None
def decodeMember (w : String) : Option PlainMember :=
  match letters w with
  | role :: tag :: nil => bind1 (readMemberTag (byteCode role)) (scalarCastTag (byteCode tag))
  | _ => None
def decodeMembers (words : List String) : Option (List PlainMember) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun d => bind1 (fun ds => Some (d :: ds)) (decodeMembers rest)) (decodeMember w)
def memberBytes (d : PlainMember) : Int :=
  scalarObjectBytes (memberKind d)
def alignUp (pos size : Int) : Int :=
  zmul (floorDiv (zsub (zadd pos size) 1) size) size
def memberBits (d : PlainMember) : Int :=
  zmul (memberBytes d) 8
def afterPlainMember (pos : Int) (d : PlainMember) : Int :=
  zadd (alignUp pos (memberBits d)) (memberBits d)
def structEnd (pos : Int) (ds : List PlainMember) : Int :=
  match ds with | nil => pos | d :: rest => structEnd (afterPlainMember pos d) rest
def largestMember (ds : List PlainMember) (initial : Int) : Int :=
  match ds with | nil => initial | d :: rest => maxZ (memberBytes d) (largestMember rest initial)
def schemaAlignment (ds : List PlainMember) : Int :=
  largestMember ds 1
def schemaBytes (isUnion : Bool) (ds : List PlainMember) : Int :=
  alignUp (if isUnion then largestMember ds 0 else floorDiv (zadd (structEnd 0 ds) 7) 8) (schemaAlignment ds)
def memberPosition (isUnion : Bool) (prior : List PlainMember) (d : PlainMember) : Int :=
  floorDiv (alignUp (if isUnion then 0 else structEnd 0 prior) (memberBits d)) 8
def memberPrefix (ds : List PlainMember) (i : Nat) := ds.take i
def memberSlot (ds : List PlainMember) (i : Nat) := ds[i]?
def projectionFits (isUnion : Bool) (ds : List PlainMember) (d : PlainMember) (ofs : Int) : Bool :=
  both (leZ 0 ofs) (both (lessZ 0 (memberBytes d))
    (both (leZ (zadd ofs (memberBytes d)) (schemaBytes isUnion ds))
    (both (zeroZ (zmod ofs (memberBytes d))) (both (zeroZ (zmod (schemaAlignment ds) (memberBytes d)))
    (leZ (schemaBytes isUnion ds) 18446744073709551616)))))
inductive PlainProjection where | plainProjection (k : ScalarKind) (vol : Bool) (ofs : Int)
open PlainProjection
def projectionAt (isUnion parentVol : Bool) (ds : List PlainMember) (d : PlainMember) (ofs : Int) :
    Option PlainProjection :=
  if projectionFits isUnion ds d ofs then Some (plainProjection (memberKind d) (either (memberVolatile d) parentVol) ofs)
  else None
def projectMember (isUnion parentVol : Bool) (ds : List PlainMember) (i : Nat) (d : PlainMember) :
    Option PlainProjection :=
  projectionAt isUnion parentVol ds d (memberPosition isUnion (memberPrefix ds i) d)
def projectSlot (isUnion parentVol : Bool) (ds : List PlainMember) (i : Nat) :
    Option PlainProjection :=
  bind1 (projectMember isUnion parentVol ds i) (memberSlot ds i)
def decodeProjection (isUnion parentVol : Bool) (words : List String) (ref : String) :
    Option PlainProjection :=
  bind1 (fun ds => bind1 (projectSlot isUnion parentVol ds) (decodeAddressIndex ref)) (decodeMembers words)
end ObjectModel

open ObjectModel

structure ScalarMemberDecl where
  scalar : ScalarDecl
  volatile : Bool := false

namespace ScalarMemberDecl
def spec (d : ScalarMemberDecl) : PlainMember := .plainMember d.scalar.kind d.volatile
def word (d : ScalarMemberDecl) := String.ofList [if d.volatile then 'V' else 'F', FrameDecl.scalarTag d.scalar]
def type (parentVol : Bool) (d : ScalarMemberDecl) : Type :=
  if d.volatile || parentVol then CTypeQualificationVolatile d.scalar.type else d.scalar.type

instance (v : Bool) (d : ScalarMemberDecl) : IsCType (d.type v) := by
  unfold type; split <;> infer_instance

theorem word_decodes (d : ScalarMemberDecl) : decodeMember d.word = some d.spec := by
  obtain ⟨s, v⟩ := d
  cases v <;> cases s with
    | floating f => cases f <;> rfl
    | integer d => cases d with
      | character => rfl
      | fixed k => cases k <;> rfl

theorem words_decode (ds : List ScalarMemberDecl) : decodeMembers (ds.map word) = some (ds.map spec) := by
  induction ds with
  | nil => rfl
  | cons d ds ih => simp only [List.map_cons, decodeMembers, word_decodes, Model.bind1, ih]
end ScalarMemberDecl

/-- CompCert metadata. The native struct or union supplies its tag and member list. -/
structure AggregateDecl where
  tag : Nat
  isUnion : Bool
  members : List ScalarMemberDecl

/-- Compatibility name for the original tagged struct or union as an expression type. -/
def DeclaredAggregate (a : AggregateDecl) (vol : Bool) : Type :=
  let fields := a.members.map (ScalarMemberDecl.type false)
  if a.isUnion then
    if vol then CTypeQualificationVolatile (CUnionType fields (some a.tag)) else CUnionType fields (some a.tag)
  else
    if vol then CTypeQualificationVolatile (CStructType fields (some a.tag)) else CStructType fields (some a.tag)

instance : IsCType (DeclaredAggregate a vol) := by
  unfold DeclaredAggregate; dsimp only; split <;> split <;> infer_instance

instance : CFieldTypes (DeclaredAggregate a vol) where
  fieldType i := a.members[i]?.map (ScalarMemberDecl.type vol)

namespace AggregateDecl
def specs (a : AggregateDecl) := a.members.map ScalarMemberDecl.spec
def words (a : AggregateDecl) := a.members.map ScalarMemberDecl.word
def offset (a : AggregateDecl) (i : Nat) (d : ScalarMemberDecl) :=
  memberPosition a.isUnion (memberPrefix a.specs i) d.spec
end AggregateDecl

/-- The declaration fixes the selected type and the target-sized storage interval. -/
structure AggregateMemberRef (a : AggregateDecl) (d : ScalarMemberDecl) where
  slot : Nat
  declared : a.members[slot]? = some d
  fits : projectionFits a.isUnion a.specs d.spec (a.offset slot d) = true

/-- Selecting a declared ordinal determines the result type. Concrete layouts
    discharge the target extent check by computation. -/
def AggregateDecl.member (a : AggregateDecl) (i : Fin a.members.length)
    (fits : projectionFits a.isUnion a.specs a.members[i.val].spec (a.offset i.val a.members[i.val]) = true := by decide) :
    AggregateMemberRef a a.members[i.val] :=
  ⟨i.val, List.getElem?_eq_getElem i.isLt, fits⟩

namespace AggregateMemberRef
variable {a : AggregateDecl} {d : ScalarMemberDecl}
def word (r : AggregateMemberRef a d) := (IntTree.intSlot .u8 r.slot).word

def expr (r : AggregateMemberRef a d) {Γ : Type u} [CContext Γ] {vol : Bool}
    (base : CExpr Γ (DeclaredAggregate a vol)) : CExpr Γ (d.type vol) :=
  letI : HasStructField (DeclaredAggregate a vol) r.slot (d.type vol) :=
    ⟨by change a.members[r.slot]?.map _ = _; rw [r.declared]; rfl⟩
  .field base r.slot

/-- The scoped reference supplies the base identifier of a local projection. -/
def localExpr (r : AggregateMemberRef a d) {Γ : Type u} [CContext Γ] {vol : Bool}
    (base : CVarRef Γ (DeclaredAggregate a vol)) : CExpr Γ (d.type vol) := r.expr (.var base)

def localWord {Γ : Type u} [CContext Γ] {vol : Bool} (base : CVarRef Γ (DeclaredAggregate a vol)) :=
  (IntTree.intSlot .u8 base.toNat).word

theorem localWord_decodes {Γ : Type u} [CContext Γ] {vol : Bool} (base : CVarRef Γ (DeclaredAggregate a vol)) :
    decodeAddressIndex (localWord base) = some base.toNat := by
  unfold decodeAddressIndex localWord; rw [IntegerModel.decode_word]; rfl

theorem projection_decodes (r : AggregateMemberRef a d) (vol : Bool) :
    decodeProjection a.isUnion vol a.words r.word =
      some (.plainProjection d.scalar.kind (d.volatile || vol) (a.offset r.slot d)) := by
  have idx : decodeAddressIndex r.word = some r.slot := by
    unfold decodeAddressIndex word; rw [IntegerModel.decode_word]; rfl
  have declared : memberSlot a.specs r.slot = some d.spec := by
    unfold memberSlot AggregateDecl.specs; rw [List.getElem?_map, r.declared]; rfl
  simp only [decodeProjection, AggregateDecl.words, ScalarMemberDecl.words_decode, Model.bind1, idx]
  change Model.bind1 _ (memberSlot a.specs r.slot) = _
  rw [declared]
  change (if projectionFits a.isUnion a.specs d.spec (a.offset r.slot d) then _ else _) = _
  rw [if_pos r.fits] <;> rfl
end AggregateMemberRef

end LeanC.Clight

namespace LeanC.Clight
open IntegerModel

/-- Encoding evidence for the field type already present in a Lean declaration. -/
class ScalarMemberEncoding (α : Type) where
  data : ScalarMemberDecl
  source : data.type false = α

instance (sz : CIntSize) (sgn : Bool) : ScalarMemberEncoding (CIntType sz sgn) where
  data := ⟨.integer (.fixed (IntKind.ofCType sz sgn)), false⟩
  source := by cases sz <;> cases sgn <;> rfl
instance : ScalarMemberEncoding (CCharType Unit) := ⟨⟨.integer .character, false⟩, rfl⟩
instance : ScalarMemberEncoding (CFloatType .F32) := ⟨⟨.floating .binary32, false⟩, rfl⟩
instance : ScalarMemberEncoding (CFloatType .F64) := ⟨⟨.floating .binary64, false⟩, rfl⟩

instance (sz : CIntSize) (sgn : Bool) : ScalarMemberEncoding (CTypeQualificationVolatile (CIntType sz sgn)) where
  data := ⟨.integer (.fixed (IntKind.ofCType sz sgn)), true⟩
  source := by cases sz <;> cases sgn <;> rfl
instance : ScalarMemberEncoding (CTypeQualificationVolatile (CCharType Unit)) := ⟨⟨.integer .character, true⟩, rfl⟩
instance : ScalarMemberEncoding (CTypeQualificationVolatile (CFloatType .F32)) := ⟨⟨.floating .binary32, true⟩, rfl⟩
instance : ScalarMemberEncoding (CTypeQualificationVolatile (CFloatType .F64)) := ⟨⟨.floating .binary64, true⟩, rfl⟩

/-- Derive the target member list and prove agreement with the original Lean fields. -/
class ScalarMemberList (fields : List Type) where
  data : List ScalarMemberDecl
  source : data.map (ScalarMemberDecl.type false) = fields

instance : ScalarMemberList [] := ⟨[], rfl⟩
instance [f : ScalarMemberEncoding α] [fs : ScalarMemberList rest] : ScalarMemberList (α :: rest) where
  data := f.data :: fs.data
  source := by simp only [List.map_cons, f.source, fs.source]

namespace AggregateDecl
def ofStruct {fields : List Type} {tag : Nat} (_ : CStructType fields (some tag)) [fs : ScalarMemberList fields] : AggregateDecl :=
  ⟨tag, false, fs.data⟩
def ofUnion {fields : List Type} {tag : Nat} (_ : CUnionType fields (some tag)) [fs : ScalarMemberList fields] : AggregateDecl :=
  ⟨tag, true, fs.data⟩
end AggregateDecl

private theorem native_field_at [fs : ScalarMemberList fields] {i : Nat} {d : ScalarMemberDecl}
    (h : fs.data[i]? = some d) : fields[i]? = some (d.type false) := by
  calc
    fields[i]? = (fs.data.map (ScalarMemberDecl.type false))[i]? := congrArg (fun xs : List Type => xs[i]?) fs.source.symm
    _ = _ := by rw [List.getElem?_map, h]; rfl

namespace AggregateMemberRef
/-- Use the actual source aggregate as the expression's type. -/
def structExpr {fields : List Type} {tag : Nat} (decl : CStructType fields (some tag)) [fs : ScalarMemberList fields]
    {d : ScalarMemberDecl} (r : AggregateMemberRef (.ofStruct decl) d)
    {Γ : Type u} [CContext Γ] (base : CExpr Γ (CStructType fields (some tag))) : CExpr Γ (d.type false) :=
  letI : HasStructField (CStructType fields (some tag)) r.slot (d.type false) := ⟨native_field_at r.declared⟩
  .field base r.slot

def unionExpr {fields : List Type} {tag : Nat} (decl : CUnionType fields (some tag)) [fs : ScalarMemberList fields]
    {d : ScalarMemberDecl} (r : AggregateMemberRef (.ofUnion decl) d)
    {Γ : Type u} [CContext Γ] (base : CExpr Γ (CUnionType fields (some tag))) : CExpr Γ (d.type false) :=
  letI : HasStructField (CUnionType fields (some tag)) r.slot (d.type false) := ⟨native_field_at r.declared⟩
  .field base r.slot
end AggregateMemberRef
end LeanC.Clight
