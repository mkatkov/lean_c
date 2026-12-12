import LeanC.Native.LayoutArithmetic

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Lib.Coqlib (align floor)

namespace Layout

variable {ce : composite_env} {co : composite} {d : CheckedMember} {i : Nat}

/-- Number of bits preceding the requested struct member, including
the cursor advances for unnamed padding and zero-width bit-fields. -/
def cursor (ce : composite_env) (start : Nat) (pos : Z) (ds : List CheckedMember) (i : Nat) : Z :=
  bitsizeof_struct ce pos (lowerMembers start (ds.take i))

theorem after_field (ce : composite_env) (start : Nat) (pos : Z) (ds : List CheckedMember)
    (present : ds[i]? = some d) :
    intOfZ (next_field ce (cursor ce start pos ds i) (lowerMember (start+i) d)) ≤
      intOfZ (bitsizeof_struct ce pos (lowerMembers start ds)) := by
  induction ds generalizing start pos i with
  | nil => simp at present
  | cons hd tl ih =>
    cases i with
    | zero =>
      cases present
      exact bitsizeof_struct_incr ce (lowerMembers (start+1) tl) (next_field ce pos (lowerMember start d))
    | succ i =>
      have next := ih (start+1) (next_field ce pos (lowerMember start hd)) (i := i) present
      rw [show start+1+i = start+(i+1) by omega] at next
      exact next

private theorem member_align (ce : composite_env) (fields : List member) {m : member}
    (h : m ∈ fields) (named : member_is_padding m = false) :
    intOfZ (alignof ce (type_member m)) ≤ intOfZ (alignof_composite ce fields) := by
  induction fields with
  | nil => cases h
  | cons hd tl ih =>
    rw [alignof_composite]
    rcases List.mem_cons.mp h with rfl | later
    · rw [named, ite_eq_right (by decide : ¬false = true), maximum]
      exact Int.le_max_left _ _
    · split
      · exact ih later
      · rw [maximum]
        exact Int.le_trans (ih later) (Int.le_max_right _ _)

private theorem union_bytes (ce : composite_env) (fields : List member) {m : member} (h : m ∈ fields) :
    intOfZ (sizeof ce (type_member m)) ≤ intOfZ (sizeof_union ce fields) := by
  induction fields with
  | nil => cases h
  | cons hd tl ih =>
    rw [sizeof_union, maximum]
    rcases List.mem_cons.mp h with rfl | later
    · exact Int.le_max_left _ _
    · exact Int.le_trans (ih later) (Int.le_max_right _ _)

/-- For a struct, the cursor after the field is bounded by the complete
extent in bits. For a union the whole individual member fits at zero. -/
def Room (ce : composite_env) (co : composite) (u : Bool) (pos : Z) (m : member) : Prop :=
  if u then pos = .Z0 ∧ intOfZ (sizeof ce (type_member m)) ≤ intOfZ co.co_sizeof
  else intOfZ (next_field ce pos m) ≤ intOfZ co.co_sizeof * 8

theorem room {ds : List CheckedMember} {u : Bool}
    (consistent : composite_consistent ce co) (formEq : co.co_su = form u)
    (fields : co.co_members = lowerMembers 0 ds) (present : ds[i]? = some d)
    (named : padding d.val = false) (attr : co.co_attr = noattr) :
    let pos := position ce u .Z0 (lowerMembers 0 (ds.take i))
    let m := lowerMember i d
    0 ≤ intOfZ pos ∧
    intOfZ (alignof ce (type_member m)) ∣ intOfZ co.co_alignof ∧ Room ce co u pos m := by
  have index := member_at ds 0 present
  rw [Nat.zero_add] at index
  have inside := List.mem_of_getElem? index
  have full := aligned_end co consistent
  rw [fields, formEq] at full
  refine ⟨?_, ?_, ?_⟩
  · cases u
    · exact bitsizeof_struct_incr ce _ .Z0
    · exact Int.le_refl 0
  · apply alignment_divides
    rw [consistent.co_consistent_alignof, fields, attr]
    exact member_align ce _ inside ((member_info _ _).2.trans named)
  · cases u with
    | true => exact ⟨rfl, Int.le_trans (union_bytes ce _ inside) full⟩
    | false =>
      have prior := after_field ce 0 .Z0 ds present
      rw [Nat.zero_add] at prior
      change intOfZ (next_field ce (cursor ce 0 .Z0 ds i) (lowerMember i d)) ≤ _
      change intOfZ (bytes_of_bits (bitsizeof_struct ce .Z0 (lowerMembers 0 ds))) ≤ _ at full
      rw [bytes_of_bits, div8, plus] at full
      have seven : intOfZ (ZArith.BinInt.Z.of_nat 7) = 7 := rfl
      rw [seven] at full
      omega

end Layout
end LeanC.Native.Aggregate
