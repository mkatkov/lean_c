import LeanC.BoundedScan
import LeanC.Clight.IntegerModel

/-!
Can one bounded iteration rule cover both finding a byte and comparing
two buffers? The existing forN bounds alone do not say which positions
were visited. Prove an exact prefix for the terminating computation and
use that prefix to bound the resource paths of the probes. This is a
reference experiment, with no new statement or export constructor.
-/

namespace Tests.LibcScan
open LeanC LeanC.Clight.IntegerModel

open LeanC.BoundedScan
variable {n : Nat}

abbrev Bytes (n : Nat) := Fin n → Int

def matchByte (xs : Bytes n) (c : Int) (i : Fin n) : Option Unit :=
  if xs i = convertInt .u8 c then some () else none

def memchr (xs : Bytes n) (c : Int) := (scan (matchByte xs c) 0).map Prod.fst

def Located (xs : Bytes n) (c : Int) : Option (Fin n) → Prop
  | none => ∀ j, xs j ≠ convertInt .u8 c
  | some i => xs i = convertInt .u8 c ∧ ∀ j : Fin n, j.val < i.val → xs j ≠ convertInt .u8 c

theorem located (xs : Bytes n) (c : Int) : Located xs c (memchr xs c) := by
  have h := (complete (matchByte xs c)).spec.2.1
  unfold memchr
  cases e : scan (matchByte xs c) 0 with
  | none => simpa [e,First,matchByte,Located] using h
  | some p =>
    obtain ⟨i,⟨⟩⟩ := p
    simpa [e,First,matchByte,Located] using h

/-- Both bytes are consumed by the same probe that supplies the
difference. There is no second load at the first mismatch. -/
def difference (xs ys : Bytes n) (i : Fin n) : Option Int :=
  let d := xs i - ys i
  if d = 0 then none else some d

def memcmp (xs ys : Bytes n) := ((scan (difference xs ys) 0).map Prod.snd).getD 0

theorem compared (xs ys : Bytes n) (hx : ∀ i, InRange .u8 (xs i))
    (hy : ∀ i, InRange .u8 (ys i)) :
    InRange .s32 (memcmp xs ys) ∧
    ((memcmp xs ys = 0 ∧ ∀ i, xs i = ys i) ∨
      ∃ i : Fin n, (∀ j : Fin n, j.val < i.val → xs j = ys j) ∧
        xs i ≠ ys i ∧ memcmp xs ys = xs i - ys i) := by
  have h := (complete (difference xs ys)).spec.2.1
  unfold memcmp
  cases e : scan (difference xs ys) 0 with
  | none =>
    refine ⟨by change InRange .s32 0; decide, .inl ⟨rfl,?_⟩⟩
    simpa [e,First,difference,Int.sub_eq_zero] using h
  | some p =>
    obtain ⟨i,d⟩ := p
    rw [e] at h
    obtain ⟨_,diff,before⟩ := h
    simp [difference,Int.sub_eq_zero] at diff before
    obtain ⟨ne,rfl⟩ := diff
    refine ⟨?_, .inr ⟨i,before,ne,rfl⟩⟩
    have a := hx i
    have b := hy i
    change 0 ≤ xs i ∧ xs i < 256 at a
    change 0 ≤ ys i ∧ ys i < 256 at b
    change -2147483648 ≤ xs i - ys i ∧ xs i - ys i < 2147483648
    omega

-- Regression cases evaluate the verified reference directly.
example : memchr (n := 0) (fun _ => 9) 9 = none := by decide +kernel
example : memchr (n := 4) (fun i => if i.val = 0 then 0 else 255) (-1) = some 1 := by decide +kernel
example : memchr (n := 2) (fun i => i.val) 256 = some 0 := by decide +kernel
example : memchr (n := 4) (fun i => i.val) 3 = some 3 := by decide +kernel
example : memchr (n := 4) (fun i => i.val) 4 = none := by decide +kernel
example : memcmp (n := 0) (fun _ => 0) (fun _ => 1) = 0 := by decide +kernel
example : memcmp (n := 3) (fun i => if i.val = 1 then 255 else 0)
    (fun i => if i.val = 2 then 255 else 0) = 255 := by decide +kernel
example : memcmp (n := 2) (fun _ => 0) (fun _ => 255) = -255 := by decide +kernel

end Tests.LibcScan
