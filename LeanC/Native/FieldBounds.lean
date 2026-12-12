import LeanC.Native.CompositeExtent

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Lib.Coqlib (align floor)


/-- Byte interval of a subobject, including the entire carrier of a bit-field. -/
structure Within (ce : composite_env) (parent ty : Ctypes.type) (off : Int) : Prop where
  nonneg : 0 ≤ off
  extent : off + intOfZ (sizeof ce ty) ≤ intOfZ (sizeof ce parent)
  aligned : intOfZ (alignof ce ty) ∣ off
  inherits : intOfZ (alignof ce ty) ∣ intOfZ (alignof ce parent)

def SliceFits : bitfield → Prop
  | .Full => True
  | .Bits sz _ p w =>
    0 ≤ intOfZ p ∧ 0 < intOfZ w ∧ intOfZ p + intOfZ w ≤ intOfZ (bitsize_intsize sz)

namespace Layout

variable {ce : composite_env} {co : composite} {id : ident} {pos off : Z} {bf : bitfield}
  {u : Bool}

def Fits (ce : composite_env) (co : composite) (ty : Ctypes.type) (off : Z) (bf : bitfield) : Prop :=
  0 ≤ intOfZ off ∧ intOfZ off + intOfZ (sizeof ce ty) ≤ intOfZ co.co_sizeof ∧
    intOfZ (alignof ce ty) ∣ intOfZ off ∧ SliceFits bf

private theorem align_zero (a : Z) (h : 0 < intOfZ a) : intOfZ (align .Z0 a) = 0 := by
  have div (x : Z) : intOfZ (ZArith.BinInt.Z.div x a) = intOfZ x / intOfZ a := by
    change intOfZ (zOfInt (if intOfZ a = 0 then 0 else if 0 < intOfZ a then intOfZ x / intOfZ a
      else if (intOfZ x) % (-intOfZ a) = 0 then -(intOfZ x / -intOfZ a)
      else -(intOfZ x / -intOfZ a + 1))) = _
    rw [intOfZ_zOfInt, ite_eq_right (by omega), ite_eq_left h]
  rw [align, times, div, minus, plus]
  change (0 + intOfZ a - 1) / intOfZ a * intOfZ a = 0
  rw [Int.ediv_eq_zero_of_lt (by omega) (by omega), Int.zero_mul]

private theorem plain_fits {ty : Ctypes.type} (nn : 0 ≤ intOfZ pos)
    (room : Room ce co u pos (.Member_plain id ty))
    (layout : layout_field ce pos (.Member_plain id ty) = .OK (off,bf)) :
    Fits ce co ty off bf := by
  cases layout
  have posalign : 0 < intOfZ (bitalignof ce ty) := by
    rw [bit_alignment]
    have : 0 < intOfZ (alignof ce ty) := alignof_pos ce ty
    omega
  have le : intOfZ pos ≤ intOfZ (align pos (bitalignof ce ty)) :=
    CompCert4Lean.Lib.Coqlib.align_le _ _ posalign
  have dv := divides (CompCert4Lean.Lib.Coqlib.align_divides pos _ posalign)
  rw [bit_alignment] at dv
  obtain ⟨aligned, back⟩ := aligned_byte dv
  change Fits ce co ty (ZArith.BinInt.Z.div (align pos (bitalignof ce ty)) eight) .Full
  refine ⟨by omega, ?_, aligned, trivial⟩
  cases u with
  | false =>
    change intOfZ (next_field ce pos (.Member_plain id ty)) ≤ intOfZ co.co_sizeof * 8 at room
    rw [next_field, plus, bit_size] at room
    change intOfZ (align pos (bitalignof ce ty)) + _ ≤ _ at room
    omega
  | true =>
    obtain ⟨rfl, h⟩ := room
    change intOfZ (sizeof ce ty) ≤ _ at h
    rw [align_zero _ posalign] at back
    omega


private theorem packed_layout {sz : intsize} {sg : signedness} {w : Z} {v pad : Bool}
    (layout : layout_field ce pos (.Member_bitfield id sz sg ⟨v,none⟩ w pad) = .OK (off,bf))
    (left : 0 ≤ intOfZ (floor pos (bitalignof_intsize sz)))
    (width : bitsize_intsize sz = bitalignof_intsize sz) :
    let a := bitalignof_intsize sz
    let start := floor pos a
    let next := ZArith.BinInt.Z.add start a
    let endPos := next_field ce pos (.Member_bitfield id sz sg ⟨v,none⟩ w pad)
    SliceFits bf ∧
      ((off = ZArith.BinInt.Z.div start eight ∧ intOfZ start < intOfZ endPos) ∨
       (off = ZArith.BinInt.Z.div next eight ∧ intOfZ next < intOfZ endPos ∧ 0 < intOfZ pos)) := by
  let a := bitalignof_intsize sz
  let start := floor pos a
  let next := ZArith.BinInt.Z.add start a
  have ⟨lo, hi⟩ := CompCert4Lean.Lib.Coqlib.floor_interval pos a (bitalignof_intsize_pos sz)
  change intOfZ start ≤ intOfZ pos at lo
  change intOfZ pos < intOfZ next at hi
  change 0 ≤ intOfZ start at left
  have delta : intOfZ next = intOfZ start + intOfZ a := plus _ _
  simp only [layout_field] at layout
  split at layout
  · contradiction
  rename_i positive hz
  change 0 < intOfZ w at positive
  split at layout
  · contradiction
  rename_i fits _
  change intOfZ w ≤ intOfZ (bitsize_intsize sz) at fits
  rw [width] at fits
  change intOfZ w ≤ intOfZ a at fits
  simp only [next_field, hz]
  split at layout
  · rename_i cond _
    change intOfZ (ZArith.BinInt.Z.add pos w) ≤ intOfZ next at cond
    rw [plus pos w] at cond
    cases layout
    refine ⟨?_, .inl ⟨rfl, ?_⟩⟩
    · change 0 ≤ intOfZ (ZArith.BinInt.Z.sub pos start) ∧ 0 < intOfZ w ∧
        intOfZ (ZArith.BinInt.Z.sub pos start) + intOfZ w ≤ intOfZ (bitsize_intsize sz)
      rw [minus, width]
      change _ ∧ _ ∧ _ ≤ intOfZ a
      omega
    · change intOfZ start < intOfZ (ZArith.BinInt.Z.add pos w)
      rw [plus]
      omega
  · rename_i cond _
    change intOfZ next < intOfZ (ZArith.BinInt.Z.add pos w) at cond
    rw [plus pos w] at cond
    cases layout
    refine ⟨?_, .inr ⟨rfl, ?_, ?_⟩⟩
    · change 0 ≤ (0 : Int) ∧ 0 < intOfZ w ∧ 0 + intOfZ w ≤ intOfZ (bitsize_intsize sz)
      rw [width]
      exact ⟨Int.le_refl _, positive, by rw [Int.zero_add]; exact fits⟩
    · change intOfZ next < intOfZ (ZArith.BinInt.Z.add next w)
      rw [plus next w]; omega
    · omega


/-- The bit cursor need not reach the end of a carrier. The alignment
of the containing object ensures that even the final carrier fits. -/
private theorem packed_fits {sz : intsize} {sg : signedness} {w : Z} {v pad : Bool}
    (nn : 0 ≤ intOfZ pos) (width : bitsize_intsize sz = bitalignof_intsize sz)
    (parent : intOfZ (alignof ce (type_member (.Member_bitfield id sz sg ⟨v,none⟩ w pad))) ∣
      intOfZ co.co_alignof)
    (room : Room ce co u pos (.Member_bitfield id sz sg ⟨v,none⟩ w pad))
    (layout : layout_field ce pos (.Member_bitfield id sz sg ⟨v,none⟩ w pad) = .OK (off,bf)) :
    Fits ce co (type_member (.Member_bitfield id sz sg ⟨v,none⟩ w pad)) off bf := by
  let m := member.Member_bitfield id sz sg ⟨v,none⟩ w pad
  let a := bitalignof_intsize sz
  let start := floor pos a
  let next := ZArith.BinInt.Z.add start a
  let stride := intOfZ (alignof ce (type_member m))
  have unit : intOfZ a = stride * 8 ∧ sizeof ce (type_member m) = alignof ce (type_member m) := by
    unfold stride m a
    rw [type_member]
    split <;> cases sz <;> exact ⟨rfl, rfl⟩
  have ⟨lo, hi⟩ := CompCert4Lean.Lib.Coqlib.floor_interval pos a (bitalignof_intsize_pos sz)
  change intOfZ start ≤ intOfZ pos at lo
  change intOfZ pos < intOfZ next at hi
  have dv : intOfZ a ∣ intOfZ start := by
    unfold start floor
    rw [times]
    exact Int.dvd_mul_left _ _
  have delta : intOfZ next = intOfZ start + intOfZ a := plus _ _
  have left : 0 ≤ intOfZ start := by
    apply Int.le_of_not_gt
    intro neg
    have := Int.le_of_dvd (by omega : 0 < -intOfZ start) (Int.dvd_neg.mpr dv)
    omega
  have dvNext : intOfZ a ∣ intOfZ next := by
    rw [delta]
    exact Int.dvd_add dv (Int.dvd_refl _)
  rw [unit.1] at dv dvNext
  obtain ⟨slice, cases'⟩ := packed_layout layout left width
  have facts : stride ∣ intOfZ off ∧ 0 ≤ intOfZ off ∧
      intOfZ off * 8 < intOfZ (next_field ce pos m) ∧ (pos = .Z0 → intOfZ off = 0) := by
    rcases cases' with ⟨rfl, lt⟩ | ⟨rfl, lt, nz⟩
    · obtain ⟨aligned, back⟩ := aligned_byte dv
      change intOfZ start < intOfZ (next_field ce pos m) at lt
      change stride ∣ intOfZ (ZArith.BinInt.Z.div start eight) ∧
        0 ≤ intOfZ (ZArith.BinInt.Z.div start eight) ∧
        intOfZ (ZArith.BinInt.Z.div start eight) * 8 < _ ∧
        (pos = .Z0 → intOfZ (ZArith.BinInt.Z.div start eight) = 0)
      refine ⟨aligned, by omega, by omega, ?_⟩
      intro zero
      rw [zero] at lo
      change intOfZ start ≤ 0 at lo
      omega
    · obtain ⟨aligned, back⟩ := aligned_byte dvNext
      change intOfZ next < intOfZ (next_field ce pos m) at lt
      refine ⟨aligned, ?_, ?_, ?_⟩
      · change 0 ≤ intOfZ (ZArith.BinInt.Z.div next eight)
        omega
      · exact back.symm ▸ lt
      · intro zero
        rw [zero] at nz
        exact False.elim (Int.lt_irrefl 0 nz)
  obtain ⟨aligned, nonneg, lt, zero⟩ := facts
  refine ⟨nonneg, ?_, aligned, slice⟩
  cases u with
  | true =>
    obtain ⟨orig, inside⟩ := room
    rw [zero orig, Int.zero_add]
    exact inside
  | false =>
    change intOfZ (next_field ce pos m) ≤ intOfZ co.co_sizeof * 8 at room
    rw [unit.2]
    exact aligned_gap (by omega) aligned (Int.dvd_trans parent (divides co.co_sizeof_alignof))

theorem fits {i : Nat} {d : CheckedMember} (nn : 0 ≤ intOfZ pos)
    (parent : intOfZ (alignof ce (type_member (lowerMember i d))) ∣ intOfZ co.co_alignof)
    (room : Room ce co u pos (lowerMember i d))
    (layout : layout_field ce pos (lowerMember i d) = .OK (off,bf)) :
    Fits ce co (type_member (lowerMember i d)) off bf := by
  obtain ⟨m,h⟩ := d
  cases m with
  | scalarField m => cases m; exact plain_fits nn room layout
  | compositeField | arrayField => exact plain_fits nn room layout
  | bitField k w v p =>
    have width : ∀ h : bitCarrierOK k = true,
        bitsize_intsize (bitSize k h) = bitalignof_intsize (bitSize k h) := by
      cases k <;> intro h <;> first | rfl | contradiction
    exact packed_fits nn (width _) parent room layout

end Layout


variable {rows : List Row} {ce : composite_env} {r : Row} {i : Nat} {d : CheckedMember}

private theorem qualified_layout (ce : composite_env) (i : Nat) (d : CheckedMember) (v : Bool) :
    sizeof ce (selectedType v d.val) = sizeof ce (type_member (lowerMember i d)) ∧
    alignof ce (selectedType v d.val) = alignof ce (type_member (lowerMember i d)) := by
  rw [← member_result i d v, memberResult]
  cases type_member (lowerMember i d) with
  | Tint sz => cases sz <;> exact ⟨rfl,rfl⟩
  | Tfloat fmt => cases fmt <;> exact ⟨rfl,rfl⟩
  | _ => exact ⟨rfl,rfl⟩

theorem Built.bounds (built : Built rows ce) (declared : r ∈ rows)
    (present : r.2.2[i]? = some d) (selectable : padding d.val = false)
    {co : composite} {off : Z} {bf : bitfield} (found : PTree.get (tempId r.1) ce = some co)
    (offset : offsetFrom ce r.2.1 .Z0 (tempId i) co.co_members = .OK (off,bf)) (v : Bool) :
    Within ce (schemaType r.2.1 r.1 v) (selectedType v d.val) (intOfZ off) ∧ SliceFits bf := by
  obtain ⟨_, other, fields, attr, formEq, consistent⟩ := built.registered declared
  cases Option.some.inj (found.symm.trans other)
  have eq := offset_at ce r.2.1 r.2.2 0 .Z0 present
  rw [Nat.zero_add] at eq
  rw [fields, eq] at offset
  obtain ⟨nn, parent, room⟩ := Layout.room consistent formEq fields present selectable attr
  obtain ⟨start, stop, aligned, bits⟩ := Layout.fits nn parent room offset
  have size : sizeof ce (schemaType r.2.1 r.1 v) = co.co_sizeof := by
    unfold schemaType
    split <;> simp only [sizeof, found]
  have align : alignof ce (schemaType r.2.1 r.1 v) = co.co_alignof := by
    unfold schemaType
    split <;> simp only [alignof, found, align_attr]
  obtain ⟨same, compatible⟩ := qualified_layout ce i d v
  refine ⟨⟨start, ?_, ?_, ?_⟩, bits⟩
  · rw [size, same]; exact stop
  · rw [compatible]; exact aligned
  · rw [align, compatible]; exact parent

theorem Within.refl (ce : composite_env) (ty : Ctypes.type) : Within ce ty ty 0 :=
  ⟨Int.le_refl _, by rw [Int.zero_add]; exact Int.le_refl _, Int.dvd_zero _, Int.dvd_refl _⟩

theorem Within.trans {first parent ty : Ctypes.type} {x y : Int}
    (a : Within ce first parent x) (b : Within ce parent ty y) : Within ce first ty (x+y) := by
  have := a.extent
  have := b.extent
  exact ⟨Int.add_nonneg a.nonneg b.nonneg, by omega,
    Int.dvd_add (Int.dvd_trans b.inherits a.aligned) b.aligned, Int.dvd_trans b.inherits a.inherits⟩

end LeanC.Native.Aggregate
