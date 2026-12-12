import LeanC.Native.CompositeRegistration

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps

/-- A plain member designates a whole object. A packed member designates
a slice of its declared width in a carrier with the declared sign and size. -/
def Slice : NativeMember → bitfield → Prop
  | .bitField k w _ _, .Bits sz sg _ n =>
      intOfZ (bitsize_intsize sz) = width k ∧
      sg = (if k.signed then .Signed else .Unsigned) ∧ n = zOfInt w
  | .bitField .., .Full => False
  | _, bf => bf = .Full

theorem layout_exists (ce : composite_env) (pos : Z) (i : Nat) (d : CheckedMember)
    (selectable : padding d.val = false) :
    ∃ off bf, layout_field ce pos (lowerMember i d) = .OK (off, bf) ∧ Slice d.val bf := by
  obtain ⟨m, h⟩ := d
  cases m with
  | scalarField m => cases m; exact ⟨_, _, rfl, rfl⟩
  | compositeField | arrayField => exact ⟨_, _, rfl, rfl⟩
  | bitField k w v p =>
    change p = false at selectable
    subst p
    change (bitCarrierOK k && (decide ((w : Int) ≤ width k) && (false || decide (0 < (w : Int))))) = true at h
    simp only [Bool.false_or, Bool.and_eq_true, decide_eq_true_eq] at h
    have size := bitSize_width k h.1
    simp only [lowerMember, layout_field]
    split
    · rename_i bad _
      change intOfZ (zOfInt w) ≤ 0 at bad
      rw [intOfZ_zOfInt] at bad
      omega
    · split
      · rename_i bad _
        change intOfZ (bitsize_intsize (bitSize k h.1)) < intOfZ (zOfInt w) at bad
        rw [intOfZ_zOfInt, size] at bad
        omega
      · split <;> exact ⟨_, _, rfl, size, rfl, rfl⟩

/-- The struct cursor advances over every earlier member, including
padding. Union members always start at the origin. -/
def position (ce : composite_env) (u : Bool) (pos : Z) (ms : List member) :=
  if u then .Z0 else bitsizeof_struct ce pos ms

def offsetFrom (ce : composite_env) (u : Bool) (pos : Z) (id : ident) (ms : members) :=
  if u then union_field_offset ce id ms else field_offset_rec ce id ms pos

theorem offset_at (ce : composite_env) (u : Bool) (ds : List CheckedMember)
    (start : Nat) (pos : Z) {i : Nat} {d : CheckedMember} (present : ds[i]? = some d) :
    offsetFrom ce u pos (tempId (start+i)) (lowerMembers start ds) =
      layout_field ce (position ce u pos (lowerMembers start (ds.take i))) (lowerMember (start+i) d) := by
  induction ds generalizing start i pos with
  | nil => simp at present
  | cons hd tl ih =>
    cases i with
    | zero =>
      cases present
      cases u <;> simp only [offsetFrom, position, Bool.false_eq_true, ite_false, ite_true,
        List.take_zero, lowerMembers, bitsizeof_struct, field_offset_rec, union_field_offset, Nat.add_zero]
      all_goals split <;> try rfl
      all_goals
        rename_i neq _
        exact False.elim (neq (member_info start d).1.symm)
    | succ i =>
      have diff : tempId (start+(i+1)) ≠ tempId start := fun eq => by
        have := tempId_injective eq
        omega
      have next := ih (start+1) (next_field ce pos (lowerMember start hd)) (i := i) present
      rw [show start+1+i = start+(i+1) by omega] at next
      cases u <;> simp only [offsetFrom, position, Bool.false_eq_true, ite_false, ite_true,
        List.take_succ_cons, lowerMembers, bitsizeof_struct, field_offset_rec, union_field_offset]
      all_goals split <;> try exact next
      all_goals
        rename_i eq _
        exact False.elim (diff (eq.trans (member_info start hd).1))

variable {rows : List Row} {ce : composite_env} {r : Row} {i : Nat} {d : CheckedMember}

/-- A non-padding source ordinal always resolves through CompCert's own
struct or union offset function. No successful layout premise is needed. -/
theorem Built.offset (built : Built rows ce) (declared : r ∈ rows)
    (present : r.2.2[i]? = some d) (selectable : padding d.val = false) :
    ∃ co off bf, PTree.get (tempId r.1) ce = some co ∧
      offsetFrom ce r.2.1 .Z0 (tempId i) co.co_members = .OK (off, bf) ∧ Slice d.val bf := by
  obtain ⟨co, found, fields, _⟩ := built.registered declared
  have eq := offset_at ce r.2.1 r.2.2 0 .Z0 present
  rw [Nat.zero_add] at eq
  obtain ⟨off, bf, ok, shape⟩ := layout_exists ce
    (position ce r.2.1 .Z0 (lowerMembers 0 (r.2.2.take i))) i d selectable
  exact ⟨co, off, bf, found, by rw [fields, eq, ok], shape⟩

end LeanC.Native.Aggregate
