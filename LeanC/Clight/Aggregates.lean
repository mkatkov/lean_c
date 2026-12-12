import LeanC.Clight.Objects

namespace LeanC.Clight
open IntegerModel ScalarModel

namespace ObjectModel
open Model (bind1)
open List
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev letters := String.toList
private abbrev byteCode := Char.toNat
private abbrev floorDiv (a b : Int) := a / b
private abbrev zadd := Int.add
private abbrev zsub := Int.sub
private abbrev zmul := Int.mul
private abbrev zmod := Int.emod
private abbrev maxZ := @max Int _
private abbrev both := Bool.and
private abbrev either := Bool.or
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev zeroZ (a : Int) := decide (a = 0)

inductive PlainMember where | plainMember (k : ScalarKind) (vol : Bool)
open PlainMember
def memberKind (d : PlainMember) : ScalarKind := object_shared% "memberKind"
def memberVolatile (d : PlainMember) : Bool := object_shared% "memberVolatile"
def readMemberTag (role : Nat) (k : ScalarKind) : Option PlainMember := object_shared% "readMemberTag"
def decodeMember (w : String) : Option PlainMember := object_shared% "decodeMember"
def decodeMembers (words : List String) : Option (List PlainMember) := object_shared% "decodeMembers"
def memberBytes (d : PlainMember) : Int := object_shared% "memberBytes"
def alignUp (pos size : Int) : Int := object_shared% "alignUp"
def memberBits (d : PlainMember) : Int := object_shared% "memberBits"
def afterPlainMember (pos : Int) (d : PlainMember) : Int := object_shared% "afterPlainMember"
def structEnd (pos : Int) (ds : List PlainMember) : Int := object_shared% "structEnd"
def largestMember (ds : List PlainMember) (initial : Int) : Int := object_shared% "largestMember"
def schemaAlignment (ds : List PlainMember) : Int := object_shared% "schemaAlignment"
def schemaBytes (isUnion : Bool) (ds : List PlainMember) : Int := object_shared% "schemaBytes"
def memberPosition (isUnion : Bool) (prior : List PlainMember) (d : PlainMember) : Int := object_shared% "memberPosition"
def memberPrefix (ds : List PlainMember) (i : Nat) := ds.take i
def memberSlot (ds : List PlainMember) (i : Nat) := ds[i]?
def projectionFits (isUnion : Bool) (ds : List PlainMember) (d : PlainMember) (ofs : Int) : Bool :=
  object_shared% "projectionFits"
inductive PlainProjection where | plainProjection (k : ScalarKind) (vol : Bool) (ofs : Int)
open PlainProjection
def projectionAt (isUnion parentVol : Bool) (ds : List PlainMember) (d : PlainMember) (ofs : Int) :
    Option PlainProjection := object_shared% "projectionAt"
def projectMember (isUnion parentVol : Bool) (ds : List PlainMember) (i : Nat) (d : PlainMember) :
    Option PlainProjection := object_shared% "projectMember"
def projectSlot (isUnion parentVol : Bool) (ds : List PlainMember) (i : Nat) :
    Option PlainProjection := object_shared% "projectSlot"
def decodeProjection (isUnion parentVol : Bool) (words : List String) (ref : String) :
    Option PlainProjection := object_shared% "decodeProjection"
end ObjectModel

open ObjectModel

structure ScalarMemberDecl where
  scalar : ScalarDecl
  volatile : Bool := false

namespace ScalarMemberDecl
def spec (d : ScalarMemberDecl) : PlainMember := .plainMember d.scalar.kind d.volatile
def word (d : ScalarMemberDecl) := String.mk [if d.volatile then 'V' else 'F', FrameDecl.scalarTag d.scalar]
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

/-- A nominal declaration. The tag, kind and member table participate in the expression type. -/
structure AggregateDecl where
  tag : Nat
  isUnion : Bool
  members : List ScalarMemberDecl

inductive DeclaredAggregate (a : AggregateDecl) (vol : Bool) : Type where | mk
instance : IsCType (DeclaredAggregate a vol) := ⟨True⟩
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
