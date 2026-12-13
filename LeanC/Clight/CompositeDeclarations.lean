import LeanC.Clight.Aggregates

namespace LeanC.Clight
open IntegerModel ScalarModel ObjectModel

namespace ObjectModel
open Model (bind1)
open List
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev letters := String.toList
private abbrev byteCode := Char.toNat
private abbrev toZ := Int.ofNat
private abbrev both := Bool.and
private abbrev either := Bool.or
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev lessZ (a b : Int) := decide (a < b)

inductive NativeMember where
  | scalarField (d : PlainMember)
  | compositeField (isUnion : Bool) (tag : Nat) (vol : Bool)
  | bitField (k : IntKind) (w : Nat) (vol padding : Bool)
  | arrayField (k : ScalarKind) (count : Nat) (vol : Bool)
open NativeMember IntKind ScalarKind
def readCompositeRole (c tag : Nat) : Option NativeMember :=
  if sameN c 83 then Some (compositeField false tag false) else
  if sameN c 115 then Some (compositeField false tag true) else
  if sameN c 85 then Some (compositeField true tag false) else
  if sameN c 117 then Some (compositeField true tag true) else None
def bitCarrierOK (k : IntKind) : Bool :=
  match k with | s64 | u64 => false | _ => true
def bitWidthOK (k : IntKind) (w : Nat) (padding : Bool) : Bool :=
  both (bitCarrierOK k) (both (leZ (toZ w) (width k)) (either padding (lessZ 0 (toZ w))))
def signedBitKind (k : IntKind) : IntKind :=
  match k with | u8 => s8 | u16 => s16 | u32 => s32 | u64 => s64 | _ => k
def bitResultKind (k : IntKind) (w : Nat) : IntKind :=
  if lessZ (toZ w) (width k) then signedBitKind k else k
def readBitTag (role : Nat) (k : ScalarKind) (w : Nat) : Option NativeMember :=
  match k with
  | scalarFloat _ => None
  | scalarInt i =>
      if sameN role 66 then (if bitWidthOK i w false then Some (bitField i w false false) else None) else
      if sameN role 98 then (if bitWidthOK i w false then Some (bitField i w true false) else None) else
      if sameN role 80 then (if bitWidthOK i w true then Some (bitField i w false true) else None) else
      if sameN role 112 then (if bitWidthOK i w true then Some (bitField i w true true) else None) else None

def readBitWidth (role tag w : Nat) : Option NativeMember :=
  bind1 (fun k => readBitTag role k w) (scalarCastTag tag)
def readScalarPayload (header payload : String) : Option NativeMember :=
  match letters payload with
  | nil => bind1 (fun d => Some (scalarField d)) (decodeMember header)
  | _ => None
def readArraySize (role tag n : Nat) : Option NativeMember :=
  if lessZ 0 (toZ n) then bind1 (fun k => Some (arrayField k n (sameN role 97))) (scalarCastTag tag)
  else None
def readMemberPayload (role tag : Nat) (header payload : String) : Option NativeMember :=
  if either (sameN role 70) (sameN role 86) then readScalarPayload header payload
  else if either (sameN role 65) (sameN role 97) then bind1 (readArraySize role tag) (decodeAddressIndex payload)
  else bind1 (readBitWidth role tag) (decodeAddressIndex payload)
def decodeNativeMember (header payload : String) : Option NativeMember :=
  match letters header with
  | c :: nil => bind1 (readCompositeRole (byteCode c)) (decodeAddressIndex payload)
  | role :: tag :: nil => readMemberPayload (byteCode role) (byteCode tag) header payload
  | _ => None
def decodeMemberPair (p : String × String) := decodeNativeMember p.1 p.2
def decodeNativeMembers (words : List (String × String)) : Option (List NativeMember) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun d => bind1 (fun ds => Some (d :: ds)) (decodeNativeMembers rest)) (decodeMemberPair w)

end ObjectModel

/-- A tagged aggregate uses its original member list in the source type. -/
def nativeAggregateType (fields : List Type) (isUnion : Bool) (tag : Nat) (vol : Bool) : Type :=
  if isUnion then
    if vol then CTypeQualificationVolatile (CUnionType fields (some tag)) else CUnionType fields (some tag)
  else
    if vol then CTypeQualificationVolatile (CStructType fields (some tag)) else CStructType fields (some tag)

mutual
/-- Evidence that a target member comes from this particular native type.
Type class search builds the evidence from the original declaration, recursively. -/
inductive MemberEncoding : Type → Type 1 where
  | scalar {α : Type} (d : ScalarMemberEncoding α) : MemberEncoding α
  | array {α : Type} [IsPointedCType α] (d : ScalarMemberEncoding α) (n : Nat) (positive : 0 < n) :
      MemberEncoding (CGlobalStaticMemoryBlock α n)
  | bits {α : Type} (c : CBitfieldCarrier α) (n : Nat) (padding : Bool) (h : c.widthOK n padding = true) :
      MemberEncoding (@CBitfield α c n padding h)
  | composite {fields : List Type} (isUnion : Bool) (tag : Nat) (vol : Bool) (contents : MemberEncodings fields) :
      MemberEncoding (nativeAggregateType fields isUnion tag vol)
inductive MemberEncodings : List Type → Type 1 where
  | nil : MemberEncodings []
  | cons {α : Type} {rest : List Type} (first : MemberEncoding α) (tail : MemberEncodings rest) :
      MemberEncodings (α :: rest)
end
attribute [class] MemberEncoding MemberEncodings

instance [d : ScalarMemberEncoding α] : MemberEncoding α := .scalar d
instance [IsPointedCType α] [d : ScalarMemberEncoding α] (n : Nat) [NeZero n] :
    MemberEncoding (CGlobalStaticMemoryBlock α n) := .array d n (Nat.pos_of_ne_zero (NeZero.ne n))
instance [c : CBitfieldCarrier α] (n padding) (h : c.widthOK n padding = true) :
    MemberEncoding (CBitfield α n padding h) := .bits c n padding h
instance [ds : MemberEncodings fs] (tag : Nat) : MemberEncoding (CStructType fs (some tag)) :=
  .composite false tag false ds
instance [ds : MemberEncodings fs] (tag : Nat) : MemberEncoding (CUnionType fs (some tag)) :=
  .composite true tag false ds
instance [ds : MemberEncodings fs] (tag : Nat) : MemberEncoding (CTypeQualificationVolatile (CStructType fs (some tag))) :=
  .composite false tag true ds
instance [ds : MemberEncodings fs] (tag : Nat) : MemberEncoding (CTypeQualificationVolatile (CUnionType fs (some tag))) :=
  .composite true tag true ds
instance : MemberEncodings [] := .nil
instance [d : MemberEncoding α] [ds : MemberEncodings fs] : MemberEncodings (α :: fs) := .cons d ds

private def slotWord (i : Nat) := (IntTree.intSlot .u8 i).word
private theorem slotWord_decode (i : Nat) : decodeAddressIndex (slotWord i) = some i := by
  unfold decodeAddressIndex slotWord; rw [decode_word]; rfl

def MemberEncoding.spec : MemberEncoding α → NativeMember
  | .scalar d => .scalarField d.data.spec
  | @MemberEncoding.array _ _ d n _ => .arrayField d.data.scalar.kind n d.data.volatile
  | .bits c w p _ => .bitField (.ofCType c.size c.signed) w c.volatile p
  | .composite u tag v _ => .compositeField u tag v

def MemberEncoding.word : MemberEncoding α → String × String
  | .scalar d => (d.data.word, "")
  | @MemberEncoding.array _ _ d n _ => (String.ofList [if d.data.volatile then 'a' else 'A', FrameDecl.scalarTag d.data.scalar], slotWord n)
  | .bits c w p _ =>
    let role := if p then (if c.volatile then 'p' else 'P') else (if c.volatile then 'b' else 'B')
    let k := IntKind.ofCType c.size c.signed
    (String.ofList [role, FrameDecl.scalarTag (.integer (.fixed k))], slotWord w)
  | .composite u tag v _ => (if u then (if v then "u" else "U") else (if v then "s" else "S"), slotWord tag)

def MemberEncodings.words : MemberEncodings fs → List (String × String)
  | .nil => [] | .cons d ds => d.word :: ds.words
def MemberEncodings.specs : MemberEncodings fs → List NativeMember
  | .nil => [] | .cons d ds => d.spec :: ds.specs

/-- Inherited volatile qualification preserves the declaration identity, carrier
    and width. A padding field stays padding. -/
def MemberEncoding.inheritVolatile : MemberEncoding α → Type
  | .scalar d => d.data.type true
  | @MemberEncoding.array _ _ d n _ => CGlobalStaticMemoryBlock (d.data.type true) n
  | .bits c n p h => CBitfield (CTypeQualificationVolatile (CIntType c.size c.signed)) n p h
  | .composite (fields := fs) u tag _ _ => nativeAggregateType fs u tag true

def MemberEncoding.withVolatile : (d : MemberEncoding α) → MemberEncoding d.inheritVolatile
  | .scalar d => .scalar ⟨⟨d.data.scalar, true⟩, by simp [inheritVolatile, ScalarMemberDecl.type]⟩
  | @MemberEncoding.array _ _ d n h => .array ⟨⟨d.data.scalar, true⟩, by simp [ScalarMemberDecl.type]⟩ n h
  | .bits c n p h => .bits (inferInstance : CBitfieldCarrier (CTypeQualificationVolatile (CIntType c.size c.signed))) n p h
  | .composite u tag _ ds => .composite u tag true ds

theorem MemberEncoding.inherited_spec (d : MemberEncoding α) :
    d.withVolatile.spec = match d.spec with
      | .scalarField (.plainMember k _) => .scalarField (.plainMember k true)
      | .arrayField k n _ => .arrayField k n true
      | .compositeField u tag _ => .compositeField u tag true
      | .bitField k n _ p => .bitField k n true p := by
  cases d <;> rfl

def MemberEncodings.volatileTypes : MemberEncodings fs → List Type
  | .nil => []
  | .cons d ds => d.inheritVolatile :: ds.volatileTypes

instance [ds : MemberEncodings fs] (tag : Option Nat) :
    CFieldTypes (CTypeQualificationVolatile (CStructType fs tag)) where
  fieldType i := ds.volatileTypes[i]?

instance [ds : MemberEncodings fs] (tag : Option Nat) :
    CFieldTypes (CTypeQualificationVolatile (CUnionType fs tag)) where
  fieldType i := ds.volatileTypes[i]?

private theorem scalar_member_decode (d : ScalarMemberDecl) :
    decodeMemberPair (d.word, "") = some (.scalarField d.spec) := by
  obtain ⟨s, v⟩ := d
  have h : readScalarPayload (ScalarMemberDecl.word ⟨s, v⟩) "" =
      some (.scalarField (ScalarMemberDecl.spec ⟨s, v⟩)) := by
    change Model.bind1 (fun d => some (NativeMember.scalarField d)) (decodeMember _) = _
    rw [ScalarMemberDecl.word_decodes]
    rfl
  simp only [decodeMemberPair, decodeNativeMember, ObjectModel.letters, ScalarMemberDecl.word,
    String.toList_ofList]
  cases v <;> exact h

theorem bit_width_agrees (c : CBitfieldCarrier α) (w : Nat) (p : Bool) :
    bitWidthOK (.ofCType c.size c.signed) w p = c.widthOK w p := by
  obtain ⟨sz, s, v, h⟩ := c
  have w8 : ((w : Int) ≤ 8) ↔ w ≤ 8 := by omega
  have w16 : ((w : Int) ≤ 16) ↔ w ≤ 16 := by omega
  have w32 : ((w : Int) ≤ 32) ↔ w ≤ 32 := by omega
  cases sz <;> cases s <;>
    simp [bitWidthOK, bitCarrierOK, IntKind.ofCType, width, CBitfieldCarrier.widthOK,
      both, either, leZ, lessZ, toZ, w8, w16, w32]

theorem bitfield_result_type (c : CBitfieldCarrier α) (w : Nat) (parentVol : Bool) :
    c.resultType w parentVol =
      (ScalarMemberDecl.mk (.integer (.fixed (bitResultKind (.ofCType c.size c.signed) w))) c.volatile).type parentVol := by
  have bits : width (.ofCType c.size c.signed) = ((8 * CTypeSize.size_of c.size : Nat) : Int) := by
    cases c.size <;> cases c.signed <;> rfl
  have kind : bitResultKind (.ofCType c.size c.signed) w =
      IntKind.ofCType c.size (c.signed || decide (w < 8 * CTypeSize.size_of c.size)) := by
    unfold bitResultKind
    have comparison : Int.ofNat w < width (.ofCType c.size c.signed) ↔ w < 8 * CTypeSize.size_of c.size := by
      rw [bits]; exact Int.ofNat_lt
    simp only [lessZ, toZ, decide_eq_true_eq, comparison]
    by_cases h : w < 8 * CTypeSize.size_of c.size <;>
      simp only [h, if_true, if_false, decide_true, decide_false, Bool.or_true, Bool.or_false] <;>
      cases c.size <;> cases c.signed <;> rfl
  rw [kind]
  have rep (sz : CIntSize) (s v parent : Bool) :
      (ScalarMemberDecl.mk (.integer (.fixed (.ofCType sz s))) v).type parent =
      (if v || parent then CTypeQualificationVolatile (CIntType sz s) else CIntType sz s) := by
    cases sz <;> cases s <;> cases v <;> cases parent <;> rfl
  exact (rep _ _ _ _).symm

private theorem bit_member_decode (k : IntKind) (w : Nat) (v p : Bool)
    (valid : bitWidthOK k w p = true) :
    let role := if p then (if v then 'p' else 'P') else (if v then 'b' else 'B')
    let tag := FrameDecl.scalarTag (.integer (.fixed k))
    decodeMemberPair (String.ofList [role, tag], slotWord w) = some (.bitField k w v p) := by
  simp only [decodeMemberPair, decodeNativeMember, ObjectModel.letters, String.toList_ofList]
  cases p <;> cases v <;>
    change Model.bind1 _ (decodeAddressIndex (slotWord w)) = _ <;>
    rw [slotWord_decode] <;> cases k <;> first | contradiction |
    change (if bitWidthOK _ w _ then _ else _) = _ <;> rw [if_pos valid]

private theorem array_member_decode (d : ScalarDecl) (n : Nat) (positive : 0 < n) (v : Bool) :
    decodeMemberPair (String.ofList [if v then 'a' else 'A', FrameDecl.scalarTag d], slotWord n) =
      some (.arrayField d.kind n v) := by
  have ok : lessZ 0 (toZ n) = true := by unfold lessZ toZ; simp [positive]
  simp only [decodeMemberPair, decodeNativeMember, ObjectModel.letters, String.toList_ofList]
  cases v <;> change Model.bind1 (readArraySize _ _) (decodeAddressIndex (slotWord n)) = _ <;>
    rw [slotWord_decode] <;> simp only [Model.bind1,readArraySize,ok,ite_true]
  all_goals cases d with
    | floating f => cases f <;> rfl
    | integer k => cases k with
      | character => rfl
      | fixed k => cases k <;> rfl

theorem MemberEncoding.word_decodes (d : MemberEncoding α) :
    decodeMemberPair d.word = some d.spec := by
  cases d with
  | scalar m => exact scalar_member_decode m.data
  | array d n h => exact array_member_decode d.data.scalar n h d.data.volatile
  | bits c w p h => exact bit_member_decode _ w _ p (by rw [bit_width_agrees]; exact h)
  | composite u tag v ds =>
    cases u <;> cases v <;> change Model.bind1 _ (decodeAddressIndex (slotWord tag)) = _ <;>
      rw [slotWord_decode] <;> rfl

theorem MemberEncodings.words_decode : (ds : MemberEncodings fs) →
    decodeNativeMembers ds.words = some ds.specs
  | .nil => rfl
  | .cons d ds => by
    simp only [words, specs, decodeNativeMembers, d.word_decodes, ds.words_decode, Model.bind1]

/-- A composite entry contains just the data needed by CompCert. -/
structure CompositeEncoding where
  isUnion : Bool
  tag : String
  members : List (String × String)
  deriving DecidableEq

/-- Visit nested declarations before their uses. The Clight lowering and
the legacy word encoder share the same traversal of the source fields. -/
abbrev MemberEncodings.Visitor (R : Type) :=
  {fields : List Type} → Bool → Nat → MemberEncodings fields → R

mutual
def MemberEncoding.collect {R : Type} (visit : MemberEncodings.Visitor R) :
    MemberEncoding α → List R
  | .scalar _ | @MemberEncoding.array .. | .bits .. => []
  | .composite u tag _ ds => ds.collect visit ++ [visit u tag ds]
def MemberEncodings.collect {R : Type} (visit : MemberEncodings.Visitor R) :
    MemberEncodings fs → List R
  | .nil => []
  | .cons d ds => d.collect visit ++ ds.collect visit
end

def CompositeEncoding.encode : MemberEncodings.Visitor CompositeEncoding :=
  fun u tag ds => ⟨u, slotWord tag, ds.words⟩

def MemberEncoding.dependencies (d : MemberEncoding α) := d.collect CompositeEncoding.encode
def MemberEncodings.dependencies (ds : MemberEncodings fs) := ds.collect CompositeEncoding.encode

/-- Register the dependencies of the original declaration before the declaration itself.
Identical definitions can occur at several fields. Distinct definitions that claim
the same tag remain in the list so that CompCert rejects the conflict. -/
def CompositeEncoding.declarations {fields : List Type} (u : Bool) (tag : Nat) (ds : MemberEncodings fields) :=
  (ds.dependencies ++ [CompositeEncoding.mk u (slotWord tag) ds.words]).eraseDups

def CompositeEncoding.ofStruct {fields : List Type} {tag : Nat} (_ : CStructType fields (some tag))
    [ds : MemberEncodings fields] := declarations false tag ds

def CompositeEncoding.ofUnion {fields : List Type} {tag : Nat} (_ : CUnionType fields (some tag))
    [ds : MemberEncodings fields] := declarations true tag ds

private theorem mem_unique_rows (x : CompositeEncoding) (rows seen : List CompositeEncoding) :
    x ∈ List.eraseDupsBy.loop (· == ·) rows seen ↔ x ∈ rows ∨ x ∈ seen := by
  induction rows generalizing seen with
  | nil => simp [List.eraseDupsBy.loop]
  | cons r rows ih =>
    simp only [List.eraseDupsBy.loop]
    split
    next h =>
      have present : r ∈ seen := by simpa [List.any_eq_true] using h
      rw [ih, List.mem_cons]; grind
    next => rw [ih]; simp only [List.mem_cons]; grind

/-- The root's tag, form and members are included even when dependencies are shared. -/
theorem CompositeEncoding.root_registered (u : Bool) (tag : Nat) (ds : MemberEncodings fields) :
    CompositeEncoding.mk u (slotWord tag) ds.words ∈ declarations u tag ds := by
  simp [declarations, List.eraseDups, List.eraseDupsBy, mem_unique_rows]

/-- Obtain the base slot and field ordinals directly from a local field expression. -/
def localSelection? {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → Option (Nat × List Nat)
  | .var v => some (v.toNat, [])
  | @CExpr.field _ _ _ _ _ _ _ base i _ _ _ => (localSelection? base).map fun (slot, path) => (slot, path ++ [i])
  | _ => none

/-- The same declaration and result witnesses apply to a field chain
regardless of how the containing object is reached. -/
inductive SelectionFrom {Γ : Type u} [CContext Γ] {S : Type} [IsCType S] (origin : CExpr Γ S) :
    {α : Type} → [IsCType α] → CExpr Γ α → List Nat → Prop where
  | here : SelectionFrom origin origin []
  | field {β α : Type} [IsCType β] [IsCType α] [CFieldTypes β] {base : CExpr Γ β} {path : List Nat}
      (previous : SelectionFrom origin base path) (i : Nat) (member : Type)
      [HasStructField β i member] [CFieldResult member α] :
      SelectionFrom origin (.field base i member : CExpr Γ α) (path ++ [i])

/-- A path starting at a local keeps the original local slot. -/
abbrev LocalSelection {Γ : Type u} [CContext Γ] {S : Type} [IsCType S] (root : CVarRef Γ S)
    {α : Type} [IsCType α] (e : CExpr Γ α) (path : List Nat) :=
  SelectionFrom (.var root) e path

theorem LocalSelection.field {Γ : Type u} [CContext Γ] {S : Type} [IsCType S] {root : CVarRef Γ S}
    {β α : Type} [IsCType β] [IsCType α] [CFieldTypes β] {base : CExpr Γ β} {path : List Nat}
    (previous : LocalSelection root base path) (i : Nat) (member : Type)
    [HasStructField β i member] [CFieldResult member α] :
    LocalSelection root (.field base i member : CExpr Γ α) (path ++ [i]) :=
  SelectionFrom.field previous i member

theorem LocalSelection.exact {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    {root : CVarRef Γ S} {e : CExpr Γ α} {path : List Nat} (p : LocalSelection root e path) :
    localSelection? e = some (root.toNat, path) := by
  induction p with
  | here => rfl
  | field _ _ _ ih => simp [localSelection?, ih]

structure SelectionWords where
  rootSlot : String
  path : List String

def selectionWords? {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] (e : CExpr Γ α) :=
  (localSelection? e).map fun (slot, path) => SelectionWords.mk (slotWord slot) (path.map slotWord)

theorem LocalSelection.words_exact {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    {root : CVarRef Γ S} {e : CExpr Γ α} {path : List Nat} (p : LocalSelection root e path) :
    ∃ words, selectionWords? e = some words ∧ decodeAddressIndex words.rootSlot = some root.toNat ∧
      words.path.mapM decodeAddressIndex = some path := by
  refine ⟨⟨slotWord root.toNat, path.map slotWord⟩, by simp [selectionWords?, p.exact], slotWord_decode _, ?_⟩
  change (path.map slotWord).mapM decodeAddressIndex = some path
  clear p
  induction path with
  | nil => rfl
  | cons i rest ih =>
    simp only [List.map_cons, List.mapM_cons, slotWord_decode, ih]; rfl

/-- All fields of this request come from the declaration, the original term
    and its result type. A local path designates at least one member. -/
structure FieldRequest where
  declarations : List CompositeEncoding
  root : CompositeEncoding
  volatileRoot : Bool
  selection : SelectionWords
  result : String × String

private def fieldRequest {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [result : MemberEncoding α]
    (u vol : Bool) (tag : Nat) (ds : MemberEncodings fields) (e : CExpr Γ α) :
    Option FieldRequest := do
  let selection ← selectionWords? e
  if selection.path.isEmpty then none else
    some ⟨CompositeEncoding.declarations u tag ds, ⟨u, slotWord tag, ds.words⟩, vol, selection, result.word⟩

def qualifiedAggregate (α : Type) [IsCType α] (vol : Bool) : Type :=
  if vol then CTypeQualificationVolatile α else α

instance [IsCType α] (v : Bool) : IsCType (qualifiedAggregate α v) := by
  unfold qualifiedAggregate; split <;> infer_instance

def LocalSelection.fromStruct {fields : List Type} {tag : Nat} (_ : CStructType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [MemberEncoding α]
    {root : CVarRef Γ (qualifiedAggregate (CStructType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (_ : LocalSelection root e path) := fieldRequest false vol tag ds e

def LocalSelection.fromUnion {fields : List Type} {tag : Nat} (_ : CUnionType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [MemberEncoding α]
    {root : CVarRef Γ (qualifiedAggregate (CUnionType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (_ : LocalSelection root e path) := fieldRequest true vol tag ds e

private theorem fieldRequest_exact {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    [result : MemberEncoding α] {base : CVarRef Γ S} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (nonempty : path ≠ []) (u vol : Bool) (tag : Nat) (ds : MemberEncodings fields) :
    ∃ r, fieldRequest u vol tag ds e = some r ∧ r.root ∈ r.declarations ∧ r.root.isUnion = u ∧ r.volatileRoot = vol ∧
      decodeAddressIndex r.root.tag = some tag ∧ decodeNativeMembers r.root.members = some ds.specs ∧
      decodeAddressIndex r.selection.rootSlot = some base.toNat ∧
      r.selection.path.mapM decodeAddressIndex = some path ∧ decodeMemberPair r.result = some result.spec := by
  obtain ⟨words, encoded, slot, indices⟩ := p.words_exact
  have hasField : words.path.isEmpty = false := by
    cases h : words.path with
    | nil => rw [h] at indices; exact False.elim (nonempty (Option.some.inj indices).symm)
    | cons => rfl
  refine ⟨⟨_, ⟨u, slotWord tag, ds.words⟩, vol, words, result.word⟩, ?_,
    CompositeEncoding.root_registered u tag ds, rfl, rfl, slotWord_decode tag, ds.words_decode,
    slot, indices, result.word_decodes⟩
  unfold fieldRequest
  rw [encoded]
  change (if words.path.isEmpty then none else some _) = _
  rw [hasField]
  rfl

theorem LocalSelection.fromStruct_exact {fields : List Type} {tag : Nat} (decl : CStructType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [result : MemberEncoding α]
    {base : CVarRef Γ (qualifiedAggregate (CStructType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (nonempty : path ≠ []) :
    ∃ r, p.fromStruct decl vol = some r ∧ r.root ∈ r.declarations ∧ r.root.isUnion = false ∧ r.volatileRoot = vol ∧
      decodeAddressIndex r.root.tag = some tag ∧ decodeNativeMembers r.root.members = some ds.specs ∧
      decodeAddressIndex r.selection.rootSlot = some base.toNat ∧
      r.selection.path.mapM decodeAddressIndex = some path ∧ decodeMemberPair r.result = some result.spec :=
  fieldRequest_exact p nonempty false vol tag ds

theorem LocalSelection.fromUnion_exact {fields : List Type} {tag : Nat} (decl : CUnionType fields (some tag)) (vol : Bool := false)
    [ds : MemberEncodings fields] {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] [result : MemberEncoding α]
    {base : CVarRef Γ (qualifiedAggregate (CUnionType fields (some tag)) vol)} {e : CExpr Γ α} {path : List Nat}
    (p : LocalSelection base e path) (nonempty : path ≠ []) :
    ∃ r, p.fromUnion decl vol = some r ∧ r.root ∈ r.declarations ∧ r.root.isUnion = true ∧ r.volatileRoot = vol ∧
      decodeAddressIndex r.root.tag = some tag ∧ decodeNativeMembers r.root.members = some ds.specs ∧
      decodeAddressIndex r.selection.rootSlot = some base.toNat ∧
      r.selection.path.mapM decodeAddressIndex = some path ∧ decodeMemberPair r.result = some result.spec :=
  fieldRequest_exact p nonempty true vol tag ds

end LeanC.Clight
