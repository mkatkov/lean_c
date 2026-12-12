import LeanC.Native.CompositeOrder
import LeanC.Native.FrameLayout

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps

def qualifiedScalar (k : ScalarKind) (vol : Bool) : Ctypes.type :=
  change_attributes (fun _ => ⟨vol, none⟩) (match k with
    | .scalarInt i => intType i
    | .scalarFloat fmt => floatType fmt)

theorem scalar_unqualified (d : ScalarDecl) :
    qualifiedScalar d.kind false = scalarExprType d := by
  cases d with
  | integer k => rw [ScalarDecl.kind, scalarExprType]; cases k.kind <;> rfl
  | floating fmt => cases fmt <;> rfl

def schemaType (u : Bool) (tag : Nat) (vol : Bool) : Ctypes.type :=
  if u then .Tunion (tempId tag) ⟨vol, none⟩ else .Tstruct (tempId tag) ⟨vol, none⟩

/-- CompCert bit-fields have an intsize carrier. A long carrier is excluded
by the existing declaration's width proof. -/
def bitSize : (k : IntKind) → bitCarrierOK k = true → intsize
  | .s8, _ | .u8, _ => .I8
  | .s16, _ | .u16, _ => .I16
  | .s32, _ | .u32, _ => .I32
  | .s64, h | .u64, h => nomatch h

theorem bitSize_width (k : IntKind) (h : bitCarrierOK k = true) :
    intOfZ (bitsize_intsize (bitSize k h)) = width k := by
  cases k <;> first | rfl | contradiction

def lowerMember (i : Nat) : CheckedMember → member
  | ⟨.scalarField (.plainMember k v), _⟩ => .Member_plain (tempId i) (qualifiedScalar k v)
  | ⟨.arrayField k n v, _⟩ =>
      .Member_plain (tempId i) (.Tarray (qualifiedScalar k v) (zOfInt n) ⟨v,none⟩)
  | ⟨.compositeField u tag v, _⟩ => .Member_plain (tempId i) (schemaType u tag v)
  | ⟨.bitField k w v p, h⟩ =>
      .Member_bitfield (tempId i) (bitSize k (Bool.and_eq_true_iff.mp h).1)
        (if k.signed then .Signed else .Unsigned) ⟨v,none⟩ (zOfInt w) p

theorem member_info (i : Nat) (d : CheckedMember) :
    name_member (lowerMember i d) = tempId i ∧
    member_is_padding (lowerMember i d) = padding d.val := by
  obtain ⟨(_|_|_|_), h⟩ := d
  · rename_i m; cases m; exact ⟨rfl,rfl⟩
  all_goals exact ⟨rfl,rfl⟩

/-- Efield carries an explicit type. The enclosing object's volatile
qualifier propagates to the selected member. -/
def memberResult (parentVol : Bool) (m : member) :=
  change_attributes (fun a => {a with attr_volatile := a.attr_volatile || parentVol}) (type_member m)

def selectedType (parentVol : Bool) : NativeMember → Ctypes.type
  | .scalarField (.plainMember k v) => qualifiedScalar k (v || parentVol)
  | .arrayField k n v => .Tarray (qualifiedScalar k v) (zOfInt n) ⟨v || parentVol,none⟩
  | .compositeField u tag v => schemaType u tag (v || parentVol)
  | .bitField k w v _ => qualifiedScalar (.scalarInt (bitResultKind k w)) (v || parentVol)

theorem member_result (i : Nat) (d : CheckedMember) (parent : Bool) :
    memberResult parent (lowerMember i d) = selectedType parent d.val := by
  obtain ⟨m, h⟩ := d
  cases m with
  | scalarField m =>
    obtain ⟨k, v⟩ := m
    cases k with
    | scalarInt k => cases k <;> rfl
    | scalarFloat f => cases f <;> rfl
  | arrayField => rfl
  | compositeField u tag v => cases u <;> rfl
  | bitField k w v p =>
    have carrier : bitCarrierOK k = true := (Bool.and_eq_true_iff.mp h).1
    simp only [memberResult, lowerMember, type_member, selectedType]
    have result : bitResultKind k w = (if (w : Int) < width k then signedBitKind k else k) := by
      unfold bitResultKind
      change (if decide ((w : Int) < width k) = true then _ else _) = _
      simp
    rw [result]
    split
    · rename_i lt _
      change intOfZ (zOfInt w) < intOfZ (bitsize_intsize (bitSize k carrier)) at lt
      rw [intOfZ_zOfInt, bitSize_width] at lt
      rw [ite_eq_left lt]
      cases k <;> first | rfl | contradiction
    · rename_i ge _
      change intOfZ (zOfInt w) ≥ intOfZ (bitsize_intsize (bitSize k carrier)) at ge
      rw [intOfZ_zOfInt, bitSize_width] at ge
      rw [ite_eq_right (by omega : ¬(w : Int) < width k)]
      cases k <;> first | rfl | contradiction

def lowerMembers (start : Nat) : List CheckedMember → List member
  | [] => []
  | d :: ds => lowerMember start d :: lowerMembers (start+1) ds

theorem member_at (ds : List CheckedMember) (start : Nat) {i : Nat} {d : CheckedMember}
    (atIndex : ds[i]? = some d) :
    (lowerMembers start ds)[i]? = some (lowerMember (start+i) d) := by
  induction ds generalizing start i with
  | nil => simp at atIndex
  | cons hd tl ih =>
    cases i with
    | zero => cases atIndex; rfl
    | succ i =>
      have next := ih (start+1) (i := i) atIndex
      rw [show start+1+i = start+(i+1) by omega] at next
      exact next

theorem name_bound (ds : List CheckedMember) (start : Nat) {i : Nat}
    (used : tempId i ∈ (lowerMembers start ds).map name_member) : start ≤ i := by
  induction ds generalizing start with
  | nil => exact False.elim (List.not_mem_nil used)
  | cons hd tl ih =>
    rw [lowerMembers, List.map_cons, (member_info _ _).1] at used
    rcases List.mem_cons.mp used with eq | later
    · exact Nat.le_of_eq (tempId_injective eq.symm)
    · exact Nat.le_of_succ_le (ih _ later)

theorem names_unique (ds : List CheckedMember) (start : Nat) :
    ((lowerMembers start ds).map name_member).Nodup := by
  induction ds generalizing start with
  | nil => exact .nil
  | cons hd tl ih =>
    rw [lowerMembers, List.map_cons, (member_info _ _).1]
    exact List.nodup_cons.mpr ⟨fun h => (Nat.lt_irrefl _) (name_bound _ _ h), ih _⟩

end LeanC.Native.Aggregate
