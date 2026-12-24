import LeanC.ByteScan

/-! A pointwise invariant for bounded byte writes. The input snapshot
is proof data. Each read in the step rule uses the current contents. -/
namespace LeanC.ByteTransfer
open LeanC.Clight.IntegerModel LeanC.Native.Heap LeanC.LibcBuffer LeanC.LibcScan

variable {h : CHeap scalarTarget} {dn sn : Int} {start off n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩}
    {src : CDynamicMemoryBlock h ⟨byte,sn⟩}
    {w now : Contents} {xs : Bytes n}

/-- Iterations always count up. Only their relative byte offsets change. -/
def index (backward : Bool) (i : Fin n) : Fin n :=
  if backward then i.rev else i

theorem index_twice (backward : Bool) (i : Fin n) : index backward (index backward i) = i := by
  cases backward <;> simp [index]

/-- Earlier destination writes must leave each unread source cell
available. This premise refers to allocation generations and offsets. -/
def ApartBefore (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (backward : Bool) (i : Fin n) (g j : Nat) : Prop :=
  ∀ k : Fin n, k.val < i.val → (g,j) ≠ (dst.id,start + (index backward k).val)

/-- Proof data shared by fills, disjoint copies and moves. The read
at a relative offset must produce the prescribed byte in every state
that preserves the locations outside earlier stores. -/
structure Plan (w : Contents) (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start n : Nat) where
  xs : Bytes n
  backward : Bool
  fits : start + n ≤ dn.toNat
  range : ∀ i, InRange .u8 (xs i)
  read : Contents → Fin n → Option Int
  snapshot : ∀ (i : Fin n) (y : Contents),
    (∀ g j, ApartBefore dst start backward i g j → y g j = w g j) →
    read y (index backward i) = some (xs (index backward i))

namespace Plan
variable (p : Plan w dst start n) {i : Fin n}

def pos (i : Fin n) : Fin n := index p.backward i

theorem pos_twice (i : Fin n) : p.pos (p.pos i) = i := index_twice _ _

theorem pos_injective {i j : Fin n} (eq : p.pos i = p.pos j) : i = j :=
  (p.pos_twice i).symm.trans ((congrArg p.pos eq).trans (p.pos_twice j))

def cell (i : Fin n) : Fin dn.toNat :=
  ⟨start + (p.pos i).val,Nat.lt_of_lt_of_le (Nat.add_lt_add_left (p.pos i).isLt _) p.fits⟩

def value (i : Fin n) := p.xs (p.pos i)
def event (i : Fin n) : (Nat × Nat) × Int := ((dst.id,(p.cell i).val),p.value i)

theorem event_injective {i j : Fin n} (eq : (p.event i).1 = (p.event j).1) : i = j :=
  p.pos_injective (Fin.ext (Nat.add_left_cancel (congrArg Prod.snd eq)))

/-- The exact footprint is the destination interval, in either order. -/
theorem writes_iff {g j : Nat} :
    (∃ i, (p.event i).1 = (g,j)) ↔ g = dst.id ∧ start ≤ j ∧ j < start+n := by
  constructor
  · rintro ⟨i,eq⟩
    have id : dst.id = g := congrArg Prod.fst eq
    have pos : start + (p.pos i).val = j := congrArg Prod.snd eq
    omega
  · rintro ⟨rfl,lo,hi⟩
    refine ⟨p.pos ⟨j-start,by omega⟩,Prod.ext rfl ?_⟩
    simp only [event,cell,pos_twice,Nat.add_sub_of_le lo]

/-- Every processed byte has its intended value. Every other byte,
including an unknown byte of the same allocation, has its initial status. -/
structure Inv (k : Nat) (y : Contents) : Prop where
  valid : ValidContents h y
  done : ∀ i : Fin n, i.val < k → y dst.id (p.cell i).val = some (p.value i)
  untouched : ∀ g j, (∀ i : Fin n, i.val < k → (g,j) ≠ (p.event i).1) → y g j = w g j

theorem initial (ok : ValidContents h w) : p.Inv 0 w :=
  ⟨ok,fun _ before => False.elim (Nat.not_lt_zero _ before),fun _ _ _ => rfl⟩

theorem inv_zero (inv : p.Inv 0 now) : now = w := by
  funext g j
  exact inv.untouched _ _ (fun _ before => False.elim (Nat.not_lt_zero _ before))

theorem load (inv : p.Inv i.val now) :
    p.read now (p.pos i) = some (p.value i) :=
  p.snapshot i now inv.untouched

theorem step (inv : p.Inv i.val now) :
    p.Inv (i.val+1) (write now dst (p.cell i) (p.value i)) := by
  refine ⟨ValidContents.write inv.valid dst (p.cell i) (p.range (p.pos i)),?_,?_⟩
  · intro j done
    by_cases same : j = i
    · subst j
      exact ite_eq_left ⟨rfl,rfl⟩
    · have distinct : j.val ≠ i.val := fun eq => same (Fin.ext eq)
      have diff : (p.cell j).val ≠ (p.cell i).val :=
        fun eq => same (p.event_injective (Prod.ext rfl eq))
      exact (ite_eq_right (fun both => diff both.2)).trans (inv.done j (by omega))
  · intro g j apart
    have diff : ¬(g = dst.id ∧ j = (p.cell i).val) :=
      fun both => apart i (Nat.lt_succ_self _) (Prod.ext both.1 both.2)
    exact (ite_eq_right diff).trans (inv.untouched g j (fun k lt => apart k (by omega)))

theorem stepOfRead {z : Int} (inv : p.Inv i.val now)
    (actual : p.read now (p.pos i) = some z) :
    p.Inv (i.val+1) (write now dst (p.cell i) z) := by
  have eq := Option.some.inj (actual.symm.trans (p.load inv))
  subst z
  exact p.step inv

theorem finish (inv : p.Inv n now) : LibcDifference.Slice now dst start p.xs := by
  refine ⟨p.fits,fun i => ?_⟩
  have done := inv.done (p.pos i) (p.pos i).isLt
  simp only [cell,value,p.pos_twice] at done
  exact done

theorem frame {g j : Nat} (inv : p.Inv n now)
    (apart : g ≠ dst.id ∨ j < start ∨ start+n ≤ j) : now g j = w g j := by
  apply inv.untouched
  intro i _ eq
  have id : g = dst.id := congrArg Prod.fst eq
  have atCell : j = start + (p.pos i).val := congrArg Prod.snd eq
  omega

/-- The final heap depends only on the original snapshot and destination. -/
def final : Contents := fun g j =>
  if inside : g = dst.id ∧ start ≤ j ∧ j - start < n then
    some (p.xs ⟨j - start,inside.2.2⟩)
  else w g j

/-- Facts available when composing two transfers through the exact
post-state. No initialized destination is assumed. -/
theorem final_valid (ok : ValidContents h w) : ValidContents h p.final := by
  intro d count ref j z known
  unfold final at known
  split at known
  · rename_i inside
    have live := ref.live
    rw [inside.1,dst.live] at live
    cases live
    cases known
    exact p.range _
  · exact ok ref j known

theorem final_slice : LibcDifference.Slice p.final dst start p.xs := by
  refine ⟨p.fits,fun i => ?_⟩
  simp [final,i.isLt]

theorem final_frame {g j : Nat} (apart : g ≠ dst.id ∨ j < start ∨ start+n ≤ j) :
    p.final g j = w g j :=
  dite_eq_right (by omega)

theorem end_eq (inv : p.Inv n now) : now = p.final := by
  funext g j
  unfold final
  split
  · rename_i inside
    have known := (p.finish inv).2 ⟨j - start,inside.2.2⟩
    have id := inside.1
    subst g
    simpa only [Nat.add_sub_of_le inside.2.1] using known
  · exact p.frame inv (by omega)

end Plan

/-- Fill uses the byte conversion of the incoming integer and does not
require the overwritten cells to be initialized. -/
def fill (w : Contents) (dst : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start n : Nat) (fits : start+n ≤ dn.toNat) (c : Int) : Plan w dst start n where
  xs _ := convertInt .u8 c
  backward := false
  fits := fits
  range _ := convert_range _ _
  read _ _ := some (convertInt .u8 c)
  snapshot _ _ _ := rfl

def Disjoint (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) : Prop :=
  dst.id ≠ src.id ∨ start+n ≤ off ∨ off+n ≤ start

/-- The exact order condition for retaining each unread source location. -/
def SafeOrder (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) (backward : Bool) : Prop :=
  ∀ i : Fin n, ApartBefore dst start backward i src.id (off + (index backward i).val)

theorem Disjoint.safe (apart : Disjoint dst start src off n) (backward : Bool) :
    SafeOrder dst start src off n backward := by
  intro i k _ eq
  have ids := (Prod.mk.inj eq).1
  have pos := (Prod.mk.inj eq).2
  have := (index backward k).isLt
  have := (index backward i).isLt
  unfold Disjoint at apart
  omega

/-- The direction choice is at the source level. It uses generation
identity and offsets within that generation. -/
def reverseNeeded (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) :=
  decide (dst.id = src.id ∧ off < start ∧ start < off+n)

/-- Direction can be decided by looking for the destination among
interior source addresses. The predicate uses only pointer equality. -/
theorem reverseNeeded_iff :
    reverseNeeded dst start src off n = true ↔
      ∃ i : Fin n, 0 < i.val ∧ (dst.id,start) = (src.id,off+i.val) := by
  rw [reverseNeeded,decide_eq_true_eq]
  constructor
  · rintro ⟨same,lo,hi⟩
    exact ⟨⟨start-off,by omega⟩,by simpa using Nat.sub_pos_of_lt lo,
      Prod.ext same (Nat.add_sub_of_le (Nat.le_of_lt lo)).symm⟩
  · rintro ⟨i,positive,eq⟩
    obtain ⟨ids,pos⟩ := Prod.mk.inj eq
    exact ⟨ids,by omega,by omega⟩

/-- Forward order is safe exactly when the first write avoids every
later read. If two positions conflict, the first write already conflicts. -/
theorem forward_iff :
    SafeOrder dst start src off n false ↔ reverseNeeded dst start src off n = false := by
  constructor
  · intro safe
    apply Bool.eq_false_iff.mpr
    intro bad
    obtain ⟨i,pos,eq⟩ := reverseNeeded_iff.mp bad
    exact safe i ⟨0,by omega⟩ pos eq.symm
  · intro ok i k earlier eq
    obtain ⟨ids,pos⟩ := Prod.mk.inj eq
    simp only [reverseNeeded,decide_eq_false_iff_not] at ok
    simp only [index,Bool.false_eq_true,ite_false] at pos
    omega

/-- Backward order has the symmetric condition with the slices exchanged. -/
theorem backward_iff :
    SafeOrder dst start src off n true ↔ reverseNeeded src off dst start n = false := by
  rw [← forward_iff]
  constructor
  · intro safe i j before clash
    have earlier : i.rev.val < j.rev.val := by simp only [Fin.val_rev]; omega
    apply safe j.rev i.rev earlier
    simpa only [index,ite_true,Fin.rev_rev,Bool.false_eq_true,ite_false] using clash.symm
  · intro safe i j before clash
    have earlier : i.rev.val < j.rev.val := by simp only [Fin.val_rev]; omega
    exact safe j.rev i.rev earlier clash.symm

theorem move_safe (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) :
    SafeOrder dst start src off n (reverseNeeded dst start src off n) := by
  cases choice : reverseNeeded dst start src off n with
  | false => exact forward_iff.mpr choice
  | true =>
    apply backward_iff.mpr
    rw [reverseNeeded,decide_eq_true_eq] at choice
    rw [reverseNeeded,decide_eq_false_iff_not]
    omega

def fromSlice (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) {backward : Bool}
    (safe : SafeOrder dst start src off n backward) : Plan w dst start n where
  xs := xs
  backward := backward
  fits := fits
  range := source.range ok
  read y i := read? y src (off + i.val : Nat)
  snapshot i y frame := by
    have inside := Nat.lt_of_lt_of_le (Nat.add_lt_add_left (index backward i).isLt off) source.1
    exact read_some.mpr ⟨⟨_,inside⟩,rfl,(frame _ _ (safe i)).trans (source.2 _)⟩

def copy (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (apart : Disjoint dst start src off n) :
    Plan w dst start n :=
  fromSlice dst start fits ok source (apart.safe false)

def move (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) : Plan w dst start n :=
  fromSlice dst start fits ok source (move_safe dst start src off n)

end LeanC.ByteTransfer
