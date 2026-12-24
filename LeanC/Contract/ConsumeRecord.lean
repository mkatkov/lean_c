import LeanC.Contract.ByteTransfer

/-! A client of the search, move and fill postconditions. On a match,
drop the prefix through the first delimiter, move the suffix left and
clear the vacated tail. A miss leaves the original contents intact. -/
namespace LeanC.ConsumeRecord
open LeanC.Native.Heap LeanC.LibcScan LeanC.LibcDifference LeanC.ByteTransfer

variable {h : CHeap scalarTarget} {count : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {w mid after : Contents} {xs : Bytes n} {c : Int}

def remaining (i : Fin n) := n - (i.val+1)

theorem partition (i : Fin n) : remaining i + (i.val+1) = n :=
  Nat.sub_add_cancel i.isLt

def suffix (xs : Bytes n) (i : Fin n) : Bytes (remaining i) := fun j =>
  xs ⟨i.val+1+j.val,by have := partition i; omega⟩

def compact (xs : Bytes n) (i : Fin n) : Bytes n := fun j =>
  if keep : j.val < remaining i then suffix xs i ⟨j.val,keep⟩ else 0

def length : Option (Fin n) → Nat
  | some i => remaining i
  | none => n

def result (xs : Bytes n) : Option (Fin n) → Bytes n
  | some i => compact xs i
  | none => xs

theorem suffix_slice (s : Slice w ref start xs) (i : Fin n) :
    Slice w ref (start+(i.val+1)) (suffix xs i) := by
  have := partition i
  refine ⟨by have := s.1; omega,fun j => ?_⟩
  rw [Nat.add_assoc]
  exact s.2 ⟨_,by omega⟩

def movePlan (ok : ValidContents h w) (s : Slice w ref start xs) (i : Fin n) :
    Plan w ref start (remaining i) :=
  move ref start (Nat.le_trans (Nat.add_le_add_left (Nat.sub_le _ _) _) s.1) ok
    (suffix_slice s i)

/-- The destination always starts to the left of the unread suffix.
No run-time direction comparison is needed for this client. -/
theorem forward (ok : ValidContents h w) (s : Slice w ref start xs) (i : Fin n) :
    (movePlan ok s i).backward = false := by
  change reverseNeeded ref start ref (start+(i.val+1)) (remaining i) = false
  rw [reverseNeeded,decide_eq_false_iff_not]
  omega

def clearPlan (s : Slice w ref start xs) (i : Fin n) (mid : Contents) :
    Plan mid ref (start + remaining i) (i.val+1) :=
  ByteTransfer.fill mid ref _ _ (by rw [Nat.add_assoc,partition]; exact s.1) 0

/-- A hit writes each byte once, in increasing order, including the
case of an empty suffix. Each event records that byte's final value. -/
theorem events (ok : ValidContents h w) (s : Slice w ref start xs)
    (i : Fin n) (mid : Contents) :
    List.ofFn (movePlan ok s i).event ++ List.ofFn (clearPlan s i mid).event =
      List.ofFn (fun j : Fin n => ((ref.id,start+j.val),compact xs i j)) := by
  apply List.ext_getElem
  · simp only [List.length_append,List.length_ofFn,partition]
  intro j _ _
  rw [List.getElem_ofFn]
  by_cases keep : j < remaining i
  · rw [List.getElem_append_left (by simpa using keep),List.getElem_ofFn]
    simp only [Plan.event,Plan.cell,Plan.value,Plan.pos,forward,ByteTransfer.index,
      Bool.false_eq_true,ite_false,compact,dite_eq_left keep]
    rfl
  · rw [List.getElem_append_right (by simpa using Nat.le_of_not_lt keep),List.getElem_ofFn]
    simp only [Plan.event,Plan.cell,Plan.value,Plan.pos,clearPlan,ByteTransfer.fill,
      ByteTransfer.index,Bool.false_eq_true,ite_false,compact,dite_eq_right keep,List.length_ofFn]
    rw [Nat.add_assoc,Nat.add_sub_of_le (Nat.le_of_not_lt keep)]
    rfl

/-- The transfer uses the live slice in the original generation.
Its complete result specifies the initialized prefix and cleared tail. -/
structure Post (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) (c : Int) (len : Nat) (after : Contents) : Prop where
  first : Located xs c (memchr xs c)
  count_eq : len = length (memchr xs c)
  valid : ValidContents h after
  contents : Slice after ref start (result xs (memchr xs c))
  frame : ∀ g j, g ≠ ref.id ∨ j < start ∨ start+n ≤ j → after g j = w g j
  unchanged : memchr xs c = none → after = w

/-- Any two providers satisfying the postcondition on the same inputs
agree on the returned length and the entire heap, including unknown cells. -/
theorem Post.unique {len len' : Nat} {after' : Contents}
    (p : Post w ref start xs c len after) (q : Post w ref start xs c len' after') :
    len = len' ∧ after = after' := by
  refine ⟨p.count_eq.trans q.count_eq.symm,?_⟩
  funext g j
  by_cases out : g ≠ ref.id ∨ j < start ∨ start+n ≤ j
  · exact (p.frame g j out).trans (q.frame g j out).symm
  · have same : g = ref.id := by omega
    subst g
    let i : Fin n := ⟨j-start,by omega⟩
    have eq := (p.contents.2 i).trans (q.contents.2 i).symm
    rw [show start+i.val = j from Nat.add_sub_of_le (by omega)] at eq
    exact eq

theorem miss (ok : ValidContents h w) (s : Slice w ref start xs)
    (absent : memchr xs c = none) : Post w ref start xs c n w := by
  refine ⟨located _ _,?_,ok,?_,fun _ _ _ => rfl,fun _ => rfl⟩
  · rw [absent]; rfl
  · rw [absent]; exact s

theorem hit (ok : ValidContents h w) (s : Slice w ref start xs) {i : Fin n}
    (found : memchr xs c = some i)
    (moved : mid = (movePlan ok s i).final)
    (cleared : after = (clearPlan s i mid).final) :
    Post w ref start xs c (remaining i) after := by
  subst after mid
  let m := movePlan ok s i
  let f := clearPlan s i m.final
  have split := partition i
  refine ⟨located _ _,by rw [found]; rfl,f.final_valid (m.final_valid ok),?_,?_,?_⟩
  · rw [found]
    refine ⟨s.1,fun j => ?_⟩
    change f.final ref.id (start+j.val) = some (compact xs i j)
    unfold compact
    split
    · rename_i keep
      rw [f.final_frame (.inr (.inl (by omega)))]
      exact m.final_slice.2 ⟨j.val,keep⟩
    · rename_i tail
      have z := f.final_slice.2 ⟨j.val - remaining i,by omega⟩
      rw [show start + remaining i + (j.val - remaining i) = start + j.val by omega] at z
      exact z
  · intro g j out
    exact (f.final_frame (by omega)).trans (m.final_frame (by omega))
  · intro absent
    rw [found] at absent
    contradiction

/-- The result length recovers the cut. An implementation that chooses a
later occurrence cannot satisfy this observation. -/
theorem Post.length_iff {len : Nat} (post : Post w ref start xs c len after)
    (i : Fin n) : len = remaining i ↔ memchr xs c = some i := by
  rw [post.count_eq]
  cases found : memchr xs c with
  | none =>
    have := partition i
    simp only [length,reduceCtorEq,iff_false]
    omega
  | some j =>
    have := partition i
    have := partition j
    simp only [length,Option.some.injEq]
    exact ⟨fun eq => Fin.ext (by omega),fun eq => congrArg remaining eq⟩

end LeanC.ConsumeRecord
