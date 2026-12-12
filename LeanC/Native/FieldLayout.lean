import LeanC.Native.FieldReadLayout

namespace LeanC.Native.Aggregate.FieldLayout
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Lib.Coqlib (align floor)
open Layout

variable {ce : composite_env} {t : Table} {rows : List Row} {ds : List CheckedMember}


private theorem division (x a : Z) (h : 0 < intOfZ a) :
    intOfZ (ZArith.BinInt.Z.div x a) = intOfZ x / intOfZ a := by
  change intOfZ (zOfInt (if intOfZ a = 0 then 0 else if 0 < intOfZ a then intOfZ x / intOfZ a
    else if (intOfZ x) % (-intOfZ a) = 0 then -(intOfZ x / -intOfZ a)
    else -(intOfZ x / -intOfZ a + 1))) = _
  rw [intOfZ_zOfInt, ite_eq_right (by omega), ite_eq_left h]

theorem roundUp (x a : Z) (h : 0 < intOfZ a) :
    intOfZ (align x a) = alignUp (intOfZ x) (intOfZ a) := by
  rw [align, times, division _ _ h, minus, plus]
  change _ = (intOfZ x + intOfZ a - 1).fdiv (intOfZ a) * intOfZ a
  rw [Int.fdiv_eq_ediv_of_nonneg _ (by omega)]
  rfl

theorem bitAlignment (k : IntKind) (ok : bitCarrierOK k = true) :
    intOfZ (bitalignof_intsize (bitSize k ok)) = width k := by
  cases k <;> first | rfl | contradiction

theorem bitPositive (k : IntKind) (ok : bitCarrierOK k = true) :
    0 < intOfZ (bitalignof_intsize (bitSize k ok)) := by
  rw [bitAlignment]
  cases k <;> decide

theorem boundary_eq (pos : Z) (k : IntKind) (ok : bitCarrierOK k = true) :
    intOfZ (floor pos (bitalignof_intsize (bitSize k ok))) = boundary k (intOfZ pos) := by
  rw [floor, times, division _ _ (bitPositive k ok), bitAlignment]
  rfl

theorem plainAlignment (ce : composite_env) (ty : Ctypes.type) :
    0 < intOfZ (bitalignof ce ty) := by
  rw [bit_alignment]
  have : 0 < intOfZ (alignof ce ty) := alignof_pos ce ty
  omega

def target (ce : composite_env) (tag : Nat) : Int × Int :=
  match PTree.get (tempId tag) ce with
  | some co => (intOfZ co.co_sizeof, intOfZ co.co_alignof)
  | none => (0,1)

/-- Agreement at the only tag that can affect a member's dimensions. -/
def Ready (t : Table) (ce : composite_env) : NativeMember → Prop
  | .compositeField _ tag _ => t tag = target ce tag
  | _ => True

theorem dimensions_eq (i : Nat) (d : CheckedMember) (ready : Ready t ce d.val) :
    dimensions t d.val = (intOfZ (sizeof ce (type_member (lowerMember i d))),
      intOfZ (alignof ce (type_member (lowerMember i d)))) := by
  obtain ⟨m,h⟩ := d
  cases m with
  | scalarField m =>
    obtain ⟨k,_⟩ := m
    cases k with
    | scalarInt k => cases k <;> rfl
    | scalarFloat f => cases f <;> rfl
  | arrayField k n v =>
    change (scalarObjectBytes k * n, scalarObjectBytes k) =
      (intOfZ (ZArith.BinInt.Z.mul (sizeof ce (qualifiedScalar k v))
        (ZArith.BinInt.Z.max .Z0 (zOfInt n))), intOfZ (alignof ce (qualifiedScalar k v)))
    rw [times, maximum, intOfZ_zOfInt, show intOfZ .Z0 = 0 from rfl, Int.max_eq_right (Int.natCast_nonneg n)]
    cases k with
    | scalarInt k => cases k <;> rfl
    | scalarFloat f => cases f <;> rfl
  | compositeField u tag v =>
    change t tag = target ce tag at ready
    change t tag = _
    rw [ready]
    cases u <;> simp only [target, lowerMember, type_member, schemaType, Bool.false_eq_true,
      ite_false, ite_true, sizeof, alignof, align_attr] <;> cases PTree.get (tempId tag) ce <;> rfl
  | bitField k w v p =>
    have ok := (Bool.and_eq_true_iff.mp h).1
    simp only [lowerMember,type_member]
    split <;> cases k <;> first | rfl | contradiction


private theorem plain_next (ce : composite_env) (ty : Ctypes.type) (pos : Z) :
    intOfZ (ZArith.BinInt.Z.add (align pos (bitalignof ce ty)) (bitsizeof ce ty)) =
    alignUp (intOfZ pos) (intOfZ (alignof ce ty) * 8) + intOfZ (sizeof ce ty) * 8 := by
  rw [plus, roundUp _ _ (plainAlignment ce ty), bit_alignment, bit_size]

theorem advance_eq (i : Nat) (d : CheckedMember) (ready : Ready t ce d.val) (pos : Z) :
    intOfZ (next_field ce pos (lowerMember i d)) = advance t (intOfZ pos) d.val := by
  have eq := dimensions_eq i d ready
  obtain ⟨m,h⟩ := d
  cases m with
  | bitField k w v p =>
    have good := (Bool.and_eq_true_iff.mp h).1
    simp only [lowerMember, next_field, advance]
    split
    · rename_i le _
      change intOfZ (zOfInt w) ≤ 0 at le
      rw [intOfZ_zOfInt] at le
      rw [roundUp _ _ (bitPositive k good), bitAlignment, ite_eq_left le]
    · rename_i gt _
      change 0 < intOfZ (zOfInt w) at gt
      rw [intOfZ_zOfInt] at gt
      rw [ite_eq_right (Int.not_le_of_gt gt)]
      split
      · rename_i le _
        simp only [ZArith.BinInt.Z.le, plus, boundary_eq, bitAlignment, intOfZ_zOfInt] at le
        rw [ite_eq_left le, plus, intOfZ_zOfInt]
      · rename_i lt _
        simp only [ZArith.BinInt.Z.gt, ZArith.BinInt.Z.lt, plus, boundary_eq, bitAlignment,
          intOfZ_zOfInt] at lt
        rw [ite_eq_right (Int.not_le_of_gt lt), plus, plus, boundary_eq, bitAlignment, intOfZ_zOfInt]
  | scalarField m => cases m; simp only [advance,eq]; exact plain_next _ _ _
  | compositeField | arrayField => simp only [advance,eq]; exact plain_next _ _ _


def AllReady (t : Table) (ce : composite_env) (ds : List CheckedMember) :=
  ∀ d ∈ ds, Ready t ce d.val

theorem endBits_eq (ready : AllReady t ce ds) (start : Nat) (pos : Z) :
    intOfZ (bitsizeof_struct ce pos (lowerMembers start ds)) = endBits t (intOfZ pos) ds := by
  induction ds generalizing start pos with
  | nil => rfl
  | cons d tail ih =>
    rw [lowerMembers, bitsizeof_struct, ih (fun _ h => ready _ (.tail _ h)),
      advance_eq _ _ (ready d (.head _)), endBits]

theorem alignment_eq (ready : AllReady t ce ds) (start : Nat) :
    intOfZ (alignof_composite ce (lowerMembers start ds)) = alignment t ds := by
  induction ds generalizing start with
  | nil => rfl
  | cons d tail ih =>
    rw [lowerMembers, alignof_composite, (member_info _ _).2, alignment]
    split
    · exact ih (fun _ h => ready _ (.tail _ h)) _
    · rw [maximum, ih (fun _ h => ready _ (.tail _ h)), dimensions_eq start d (ready d (.head _))]

theorem unionBytes_eq (ready : AllReady t ce ds) (start : Nat) :
    intOfZ (sizeof_union ce (lowerMembers start ds)) = unionBytes t ds := by
  induction ds generalizing start with
  | nil => rfl
  | cons d tail ih =>
    rw [lowerMembers, sizeof_union, maximum, ih (fun _ h => ready _ (.tail _ h)), unionBytes,
      dimensions_eq start d (ready d (.head _))]

theorem measure_eq {r : Row} (built : Built rows ce) (present : r ∈ rows)
    (ready : AllReady t ce r.2.2) : measure t r.2.1 r.2.2 = target ce r.1 := by
  obtain ⟨co, found, members, attr, formEq, ok⟩ := built.registered present
  have al : intOfZ co.co_alignof = alignment t r.2.2 := by
    rw [ok.co_consistent_alignof, attr, members]
    exact alignment_eq ready 0
  have pos : 0 < intOfZ co.co_alignof := by
    rw [ok.co_consistent_alignof, attr]
    exact alignof_composite_pos ce _ noattr
  have size : intOfZ (sizeof_composite ce co.co_su co.co_members) =
      if r.2.1 then unionBytes t r.2.2 else (endBits t 0 r.2.2 + 7) / 8 := by
    rw [formEq, members, form]
    split
    · exact unionBytes_eq ready 0
    · change intOfZ (sizeof_struct ce (lowerMembers 0 r.2.2)) = _
      unfold sizeof_struct bytes_of_bits
      rw [div8, plus, endBits_eq ready]
      rfl
  rw [target, found]
  change _ = (intOfZ co.co_sizeof, intOfZ co.co_alignof)
  rw [ok.co_consistent_sizeof, roundUp _ _ pos, size, al]
  rfl


private theorem installed (built : Built rows ce) {prior : List Row}
    (ordered : Ordered prior) (subset : ∀ r ∈ prior, r ∈ rows) (unique : UniqueTags prior) :
    ∀ tag ∈ prior.map Prod.fst, table prior tag = target ce tag := by
  induction ordered with
  | nil => simp
  | @snoc before r _ earlier ih =>
    obtain ⟨uniq,fresh⟩ := (unique_snoc r).mp unique
    have old := ih (fun _ h => subset _ (List.mem_append_left _ h)) uniq
    have ready : AllReady (table before) ce r.2.2 := by
      intro d hd
      have prev := earlier d hd
      cases eq : d.val with
      | compositeField u tag v =>
        rw [eq] at prev
        obtain ⟨fields,member⟩ := prev
        exact old tag (List.mem_map.mpr ⟨_,member,rfl⟩)
      | _ => trivial
    intro tag h
    rw [List.map_append,List.mem_append,List.map_singleton,List.mem_singleton] at h
    rw [table, List.foldl_append, List.foldl_cons, List.foldl_nil, install]
    split
    · rename_i e
      rw [e]
      exact measure_eq built (subset r (List.mem_append_right _ (.head _))) ready
    · rename_i diff
      exact old tag (h.resolve_right diff)

/-- The original member declarations determine the exact sizes and alignments
of the entire registered set, including shared nested structs and unions. -/
theorem table_eq (ordered : Ordered rows) (built : Built rows ce) :
    table rows = target ce := by
  funext tag
  by_cases known : tag ∈ rows.map Prod.fst
  · exact installed built ordered (fun _ h => h) ((registration_iff ordered).mp ⟨_,built⟩) tag known
  · rw [target, (built.fresh_iff tag).mpr known]
    clear built
    induction ordered with
    | nil => rfl
    | snoc r _ _ ih =>
      simp only [List.map_append,List.mem_append,List.map_singleton,List.mem_singleton,
        not_or] at known
      rw [table,List.foldl_append,List.foldl_cons,List.foldl_nil,install,ite_eq_right known.2]
      exact ih known.1

theorem root_eq {fs : List Type} {u : Bool} {tag : Nat} {ds : MemberEncodings fs}
    (built : Built (declarations u tag ds) ce) (v : Bool) :
    table (declarations u tag ds) tag =
      (intOfZ (sizeof ce (annotation (root u tag v ds))),
       intOfZ (alignof ce (annotation (root u tag v ds)))) := by
  rw [table_eq (declarations_ordered _ _ _) built]
  exact dimensions_eq 0 ⟨.compositeField u tag (v || false), trivial⟩ (t := target ce) (ce := ce) rfl

end LeanC.Native.Aggregate.FieldLayout
