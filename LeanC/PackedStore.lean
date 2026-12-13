import LeanC.FieldConstruction
import LeanC.OperationSequence

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

namespace Packed

/-- Replace the selected window of an unsigned carrier. A negative
argument contributes its low w bits just like an unsigned argument. -/
def replace (pos : Int) (w : Nat) (raw x : Int) : Int :=
  let p := pos.toNat
  let lo := raw.toNat % 2^p
  let bits := (x % shiftScale w).toNat <<< p
  let hi := (raw.toNat >>> (p+w)) <<< (p+w)
  ↑(lo ||| bits ||| hi)

theorem bit (pos : Int) (w : Nat) (raw x : Int) (i : Nat) :
    (replace pos w raw x).toNat.testBit i =
      if pos.toNat ≤ i ∧ i < pos.toNat + w then
        (x % shiftScale w).toNat.testBit (i-pos.toNat) else raw.toNat.testBit i := by
  simp only [replace, Int.toNat_natCast, Nat.testBit_or, Nat.testBit_mod_two_pow,
    Nat.testBit_shiftLeft, Nat.testBit_shiftRight]
  by_cases lo : i < pos.toNat
  · simp [lo,show ¬ i ≥ pos.toNat by omega,show ¬ i ≥ pos.toNat+w by omega]
  have ge : i ≥ pos.toNat := by omega
  by_cases hi : i ≥ pos.toNat+w
  · have lt : (x % shiftScale w).toNat < 2^w := by
      have h := Int.emod_lt_of_pos x (scale_pos (w : Int))
      change x % shiftScale w < ((2^((w : Int).toNat) : Nat) : Int) at h
      rw [Int.toNat_natCast] at h
      have positive : 0 < 2^w := Nat.two_pow_pos _
      omega
    have zero := Nat.testBit_mod_two_pow (x % shiftScale w).toNat w (i-pos.toNat)
    rw [Nat.mod_eq_of_lt lt,decide_eq_false (show ¬ i-pos.toNat < w by omega)] at zero
    simp only [Bool.false_and] at zero
    simp [hi,lo,show ¬ i < pos.toNat+w by omega,zero,Nat.add_sub_of_le hi]
  · simp [lo,hi,ge,show i < pos.toNat + w by omega]

variable {pos raw x : Int} {k : IntKind} {w : Nat}

theorem range (valid : (FieldRead.sliceRead k w).Admits pos raw) (x : Int) :
    rawRange (.sliceRead k w) (replace pos w raw x) := by
  obtain ⟨_,_,nonneg,stop,lo,hi⟩ := valid
  let out := replace pos w raw x
  have eq : span k = ↑((2 : Nat)^(width k).toNat) := by cases k <;> rfl
  rw [eq] at hi
  have old : raw.toNat < 2^(width k).toNat := by omega
  have same : out.toNat % 2^(width k).toNat = out.toNat := by
    apply Nat.eq_of_testBit_eq
    intro i
    rw [Nat.testBit_mod_two_pow]
    by_cases lt : i < (width k).toNat
    · simp [lt]
    have high := Nat.testBit_mod_two_pow raw.toNat (width k).toNat i
    rw [Nat.mod_eq_of_lt old,decide_eq_false lt] at high
    rw [decide_eq_false lt,bit,ite_eq_right (by omega)]
    exact high.symm
  have bound := Nat.mod_lt out.toNat (Nat.two_pow_pos (width k).toNat)
  rw [same] at bound
  have positive : 0 ≤ out := Int.natCast_nonneg _
  change 0 ≤ out ∧ out < span k
  rw [eq]
  omega


theorem window_eq {a b : Int} (signed : Bool) (w : Nat)
    (same : a % shiftScale w = b % shiftScale w) :
    windowValue signed w a = windowValue signed w b := by
  let base := windowBase signed w
  change (a-base).fmod (shiftScale w) + base = (b-base).fmod (shiftScale w) + base
  have pos := Int.le_of_lt (scale_pos (w : Int))
  rw [Int.fmod_eq_emod_of_nonneg _ pos,Int.fmod_eq_emod_of_nonneg _ pos,
    Int.sub_emod,same,← Int.sub_emod]

private theorem low (h : 0 ≤ raw) (pos : Int) (w : Nat) :
    raw.fdiv (shiftScale pos) % shiftScale w =
      ↑((raw.toNat >>> pos.toNat) % 2^w) := by
  rw [Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt (scale_pos _)),Nat.shiftRight_eq_div_pow,
    Int.natCast_emod,Int.natCast_ediv,Int.toNat_of_nonneg h]
  change _ % (↑(2^((w : Int).toNat) : Nat) : Int) = _
  rw [Int.toNat_natCast]
  rfl

private theorem read_of_admits (valid : (FieldRead.sliceRead k w).Admits pos raw) :
    readFieldValue (.sliceRead k w) pos raw =
      some (windowValue k.signed w (raw.fdiv (shiftScale pos))) := by
  obtain ⟨_,eq⟩ := (readFieldValue_domain _ _ _).mpr valid
  rw [readFieldValue] at eq ⊢
  split at eq <;> try contradiction
  rename_i cond
  rw [ite_eq_left cond]
  have sign : decide (lowerBound k < 0) = k.signed := by cases k <;> decide
  change some (windowValue (decide (lowerBound k < 0)) w (raw.fdiv (shiftScale pos))) = _
  rw [sign]

theorem read (valid : (FieldRead.sliceRead k w).Admits pos raw) (x : Int) :
    readFieldValue (.sliceRead k w) pos (replace pos w raw x) =
      some (windowValue k.signed w x) := by
  have new := range valid x
  obtain ⟨carrier,width,lo,hi,_⟩ := valid
  have ok : (FieldRead.sliceRead k w).Admits pos (replace pos w raw x) :=
    ⟨carrier,width,lo,hi,new⟩
  rw [read_of_admits ok]
  apply congrArg some
  apply window_eq
  rw [low new.1]
  have h := Int.emod_lt_of_pos x (scale_pos (w : Int))
  have hn := Int.emod_nonneg x (Int.ne_of_gt (scale_pos (w : Int)))
  have lt : (x % shiftScale w).toNat < 2^w := by
    change x % shiftScale w < ((2^((w : Int).toNat) : Nat) : Int) at h
    rw [Int.toNat_natCast] at h
    omega
  refine Eq.trans ?_ (Int.toNat_of_nonneg hn)
  apply congrArg Int.ofNat
  apply Nat.eq_of_testBit_eq
  intro i
  rw [Nat.testBit_mod_two_pow,Nat.testBit_shiftRight,bit]
  by_cases inside : i < w
  · rw [ite_eq_left (by omega),Nat.add_sub_cancel_left]
    simp [inside]
  · have zero := Nat.testBit_mod_two_pow (x % shiftScale w).toNat w i
    rw [Nat.mod_eq_of_lt lt,decide_eq_false inside] at zero
    rw [decide_eq_false inside]
    exact zero.symm


/-- Disjoint windows can be read from either side of the update, including
a window whose declared signedness differs from the destination's. -/
theorem neighbor {j : IntKind} {q : Int} {n : Nat}
    (valid : (FieldRead.sliceRead k w).Admits pos raw)
    (other : (FieldRead.sliceRead j n).Admits q raw)
    (size : span k = span j) (apart : pos+w ≤ q ∨ q+n ≤ pos) (x : Int) :
    readFieldValue (.sliceRead j n) q (replace pos w raw x) =
      readFieldValue (.sliceRead j n) q raw := by
  have new := range valid x
  obtain ⟨_,_,nonneg,_,_,_⟩ := valid
  obtain ⟨carrier,width,lo,hi,old,_⟩ := id other
  have updated : (FieldRead.sliceRead j n).Admits q (replace pos w raw x) :=
    ⟨carrier,width,lo,hi,new.1,size ▸ new.2⟩
  rw [read_of_admits updated,read_of_admits other]
  apply congrArg some
  apply window_eq
  rw [low new.1,low old]
  apply congrArg Int.ofNat
  apply Nat.eq_of_testBit_eq
  intro i
  rw [Nat.testBit_mod_two_pow,Nat.testBit_mod_two_pow,Nat.testBit_shiftRight,
    Nat.testBit_shiftRight,bit]
  by_cases inside : i < n
  · rw [ite_eq_right (by omega)]
  · simp [inside]

end Packed

namespace FieldAccess
variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {raw value : I → Int} {k : IntKind} {w : Nat}
    {bindings : I → IntegerBindings} {d : IntegerDecl}
    {rhs : CheckedInteger (ScopedDraft scope) bindings d value}
    {field : FieldAccess base source path u' tag v ds (.sliceRead k w)}

/-- Use the same coordinates as the original read. -/
def point (field : FieldAccess base source path u' tag v ds (.sliceRead k w)) : Int × Int :=
  (FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds) source).get
    (by
      obtain ⟨_,_,_,eq,_⟩ := field.resolves (FieldLayout.table (declarations u' tag ds))
      exact Option.isSome_iff_exists.mpr ⟨_,eq⟩)

theorem point_eq (field : FieldAccess base source path u' tag v ds (.sliceRead k w)) :
    FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds)
      source = some field.point := (Option.some_get _).symm

theorem admits (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    {x : Int} (ok : rawRange (.sliceRead k w) x) :
    (FieldRead.sliceRead k w).Admits field.point.2 x := by
  obtain ⟨_,eq⟩ := (field.domain x).mpr ok
  rw [observe,field.point_eq,Option.bind_some] at eq
  exact (readFieldValue_domain _ _ _).mp ⟨_,eq⟩

def updated (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw value : I → Int) (i : I) := Packed.replace field.point.2 w (raw i) (value i)

theorem afterUpdate (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (value : I → Int) (domain : Nonempty I)
    (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (resources : CExpr.ResourceProof ctx source) :
    field.PreparedRead ctx (field.updated raw value) (fun i => windowValue k.signed w (value i)) := by
  refine ⟨domain,fun i => ?_,resources⟩
  rw [observe,field.point_eq,Option.bind_some]
  exact Packed.read (field.admits (init i)) _

theorem PreparedUpdate.reload (h : field.PreparedUpdate ctx raw rhs)
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    field.PreparedRead ctx (field.updated raw value) (fun i => windowValue k.signed w (value i)) :=
  field.afterUpdate value h.domain h.initialized resources

variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {observed : I → Int}
    {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}

/-- Two accesses through the same root and declarations refer to the
same storage unit. The bit positions, widths and signs may differ. -/
structure SameCarrier (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n)) : Prop where
  offset : field.point.1 = other.point.1
  size : span k = span j

theorem sameCarrier (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (offset : field.point.1 = other.point.1 := by decide)
    (size : span k = span j := by decide) : field.SameCarrier other := ⟨offset,size⟩

/-- A disjoint field in the same declared storage unit can keep its
original observation. Both paths must refer to the same root and layout. -/
structure Neighbor (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n)) : Prop
    extends SameCarrier field other where
  apart : field.point.2 + w ≤ other.point.2 ∨ other.point.2 + n ≤ field.point.2

theorem Neighbor.read (h : field.Neighbor other) (value : I → Int)
    (prior : other.PreparedRead ctx raw observed) :
    other.PreparedRead ctx (field.updated raw value) observed := by
  refine ⟨prior.domain,fun i => ?_,prior.resources⟩
  have init := (prior.ranges i).1
  have ok : rawRange (.sliceRead k w) (raw i) := ⟨init.1,h.size.symm ▸ init.2⟩
  have read := prior.read i
  rw [observe,other.point_eq,Option.bind_some] at read ⊢
  exact (Packed.neighbor (field.admits ok) (other.admits init) h.size h.apart _).trans read

namespace SameCarrier
variable (same : field.SameCarrier other)
include same

theorem range {z : Int} (ok : rawRange (.sliceRead k w) z) : rawRange (.sliceRead j n) z :=
  ⟨ok.1,same.size ▸ ok.2⟩

theorem updated_range (value : I → Int) (init : ∀ i, rawRange (.sliceRead k w) (raw i)) (i : I) :
    rawRange (.sliceRead j n) (field.updated raw value i) :=
  same.range (Packed.range (field.admits (init i)) _)

end SameCarrier

/-- The entire storage units are disjoint. The start of the second
field alone is insufficient when the two units have different sizes. -/
def Separate (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n)) : Prop :=
  field.point.1 + scalarObjectBytes (.scalarInt k) ≤ other.point.1 ∨
  other.point.1 + scalarObjectBytes (.scalarInt j) ≤ field.point.1

theorem Separate.symm (h : field.Separate other) : other.Separate field := Or.symm h

theorem SameCarrier.not_separate (same : field.SameCarrier other) : ¬field.Separate other := by
  have l : 0 < scalarObjectBytes (.scalarInt k) := by cases k <;> decide
  have r : 0 < scalarObjectBytes (.scalarInt j) := by cases j <;> decide
  have eq := same.offset
  unfold Separate
  omega

/-- Select the word seen by a later access to the same aggregate.
A shared unit uses the computed store. An independent unit needs its
own initialized word, with non-overlap derived from the two paths. -/
inductive CarrierAfter (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (written : I → Int) : (I → Int) → Prop
  | same (h : field.SameCarrier other) : CarrierAfter field other written written
  | separate (apart : field.Separate other) {old : I → Int}
      (init : ∀ i, rawRange (.sliceRead j n) (old i)) : CarrierAfter field other written old

namespace CarrierAfter
variable {current : I → Int}

theorem shared (h : field.CarrierAfter other raw current)
    (same : field.SameCarrier other) : current = raw := by
  cases h with
  | same => rfl
  | separate apart _ => exact (same.not_separate apart).elim

/-- These two layout cases exhaust this constructor's domain.
A partial overlap of distinct units cannot use either case. -/
theorem admissible_iff :
    field.CarrierAfter other raw current ↔
      (field.SameCarrier other ∧ current = raw) ∨
      (field.Separate other ∧ ∀ i, rawRange (.sliceRead j n) (current i)) := by
  constructor
  · rintro (same | ⟨apart,init⟩)
    · exact .inl ⟨same,rfl⟩
    · exact .inr ⟨apart,init⟩
  · rintro (⟨same,rfl⟩ | ⟨apart,init⟩)
    · exact .same same
    · exact .separate apart init

theorem ranges (h : field.CarrierAfter other (field.updated raw value) current)
    (init : ∀ i, rawRange (.sliceRead k w) (raw i)) (i : I) :
    rawRange (.sliceRead j n) (current i) := by
  cases h with
  | same eq => exact eq.updated_range value init i
  | separate _ ready => exact ready i

theorem read (h : field.CarrierAfter other (field.updated raw value) current)
    (domain : Nonempty I) (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (resources : CExpr.ResourceProof ctx next := by exact sourceResources) :
    other.PreparedRead ctx current (fun i => other.result _ (h.ranges init i)) :=
  ⟨domain,fun _ => other.result_eq _ _,resources⟩

theorem write {decl : IntegerDecl} {z : I → Int}
    (h : field.CarrierAfter other (field.updated raw value) current)
    (domain : Nonempty I) (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (arg : CheckedInteger (ScopedDraft scope) bindings decl z)
    (resources : CExpr.ResourceProof ctx next (storeRhs arg.term.expr) := by exact sourceResources) :
    other.PreparedUpdate ctx current arg :=
  ⟨domain,h.ranges init,resources⟩

end CarrierAfter

namespace SameCarrier
variable (same : field.SameCarrier other)
include same

/-- The later access reads the actual updated bytes using its own
position and signedness. This applies even to overlapping union members. -/
theorem read (value : I → Int) (domain : Nonempty I)
    (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (resources : CExpr.ResourceProof ctx next := by exact sourceResources) :
    other.PreparedRead ctx (field.updated raw value)
      (fun i => other.result _ (same.updated_range value init i)) :=
  (CarrierAfter.same same).read (value := value) domain init resources

theorem write {decl : IntegerDecl} {z : I → Int} (value : I → Int) (domain : Nonempty I)
    (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (arg : CheckedInteger (ScopedDraft scope) bindings decl z)
    (resources : CExpr.ResourceProof ctx next (storeRhs arg.term.expr) := by exact sourceResources) :
    other.PreparedUpdate ctx (field.updated raw value) arg :=
  (CarrierAfter.same same).write (value := value) domain init arg resources

end SameCarrier

end FieldAccess
end LeanC.Native.Aggregate
