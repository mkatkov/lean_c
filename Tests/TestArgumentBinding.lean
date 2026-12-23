import Tests.TestCountedSubstitution
import Tests.TestLibcPrice

/-! Does checking a call on one live slice allow a proof about a
different slice of the same length? Hold the invocation, argument slots,
and resource limits fixed while changing only the proposed binding. -/
namespace Tests.ArgumentBinding

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Heap
open LeanC.LibcScan LeanC.LibcDifference Tests.LibcRegister

def request : CAllocationRequest ScalarDecl := ⟨LibcBuffer.byte,3⟩
def reserve (h : CHeap scalarTarget) := (h.allocate .fresh request (fun _ _ => true)).1
def heap := reserve (reserve (reserve (CHeap.empty scalarTarget)))
def original : CDynamicMemoryBlock heap request := ⟨0,rfl⟩
def other : CDynamicMemoryBlock heap request := ⟨1,rfl⟩
def twin : CDynamicMemoryBlock heap request := ⟨2,rfl⟩

private def put (w : Contents) (r : CDynamicMemoryBlock heap request)
    (i : Fin 3) (z : Int) := write w r i z

private theorem put_valid {w : Contents} (ok : ValidContents heap w)
    (r : CDynamicMemoryBlock heap request) (i : Fin 3) {z : Int} (hz : InRange .u8 z) :
    ValidContents heap (put w r i z) := ValidContents.write ok r i hz

/-- The first and third allocations both hold [7,3,3]. Only the first
two bytes of the second allocation are known. -/
def fill (w : Contents) (r : CDynamicMemoryBlock heap request) :=
  put (put (put w r 0 7) r 1 3) r 2 3

private theorem fill_valid {w : Contents} (ok : ValidContents heap w)
    (r : CDynamicMemoryBlock heap request) : ValidContents heap (fill w r) :=
  put_valid (put_valid (put_valid ok r 0 (by decide : InRange .u8 7))
    r 1 (by decide : InRange .u8 3)) r 2 (by decide : InRange .u8 3)

def data := fill (fill (put (put (fun _ _ => none) other 0 3) other 1 3) original) twin

theorem valid : ValidContents heap data :=
  fill_valid (fill_valid (put_valid (put_valid (ValidContents.empty heap) other 0
    (by decide : InRange .u8 3)) other 1 (by decide : InRange .u8 3)) original) twin

def front : Bytes 2 := fun i => if i.val = 0 then 7 else 3
def back : Bytes 2 := fun _ => 3

theorem frontSlice : Slice data original 0 front := ⟨by decide,fun | ⟨0,_⟩ | ⟨1,_⟩ => rfl⟩
theorem backSlice : Slice data original 1 back := ⟨by decide,fun | ⟨0,_⟩ | ⟨1,_⟩ => rfl⟩
theorem otherSlice : Slice data other 0 back := ⟨by decide,fun | ⟨0,_⟩ | ⟨1,_⟩ => rfl⟩
theorem twinSlice : Slice data twin 0 front := ⟨by decide,fun | ⟨0,_⟩ | ⟨1,_⟩ => rfl⟩

theorem answers : memchr front 7 = some 0 ∧ memchr back 7 = none ∧
    memcmp front back = 4 ∧ memcmp back front = -4 := by decide +kernel

open LeanC.Contracts.Arguments

/-- The two globals precede the three actual variable slots. -/
def frame (start n : Nat) : Frame where
  pointers i := if i = 2 then some (original.id,start) else none
  integers i := if i = 3 then some (.s32,7) else if i = 4 then some (.u64,n) else none
  separate i := by by_cases h : i = 2 <;> simp [h]

theorem bound : Search (frame 0 2) searchCall original 0 7 2 :=
  ⟨⟨2,rfl,rfl,by decide⟩,⟨3,rfl,rfl,by decide,HEq.rfl⟩,⟨4,rfl,rfl,by decide,HEq.rfl⟩,rfl⟩

theorem charged : LibcPrice.Search compareLib (frame 0 2).integers 2 28 4 3 :=
  LibcPrice.checked_search compareLib ⟨HEq.rfl,.temp _ rfl (by decide)⟩

/-- All three alternative views are valid in this very heap. The invocation's
count, work and extra price are unchanged. Even the identical copy at a
different address cannot justify a pointer result into the copy. -/
theorem wrong_buffer : ¬ Search (frame 0 2) searchCall other 0 7 2 :=
  fun h => (by decide : original.id ≠ other.id) (bound.1.unique h.1).1

theorem wrong_twin : ¬ Search (frame 0 2) searchCall twin 0 7 2 :=
  fun h => (by decide : original.id ≠ twin.id) (bound.1.unique h.1).1

theorem wrong_offset : ¬ Search (frame 0 2) searchCall original 1 7 2 :=
  fun h => (by decide : 0 ≠ 1) (bound.1.unique h.1).2

theorem wrong_needle : ¬ Search (frame 0 2) searchCall original 0 3 2 :=
  fun h => (by decide : (7 : Int) ≠ 3) (bound.2.1.unique h.2.1)

def pair : Frame where
  pointers i := if i = 2 then some (original.id,0) else if i = 3 then some (original.id,1) else none
  integers i := if i = 4 then some (.u64,2) else none
  separate i := by by_cases h : i = 4 <;> simp [h]

/-- Both views include byte one. Evaluating the slots in the opposite order
would reverse the sign of the result without changing either limit. -/
theorem overlap : Compare pair compareCall original 0 original 1 2 :=
  ⟨⟨2,rfl,rfl,by decide⟩,⟨3,rfl,rfl,by decide⟩,⟨4,rfl,rfl,by decide,HEq.rfl⟩,rfl⟩

theorem pair_charged : LibcPrice.Comparison pair.integers 2 5 :=
  (LibcPrice.comparison_iff 2 2 5 (by decide)).mpr ⟨rfl,Nat.le_refl _⟩

theorem swapped : ¬ Compare pair compareCall original 1 original 0 2 :=
  fun h => (by decide : 0 ≠ 1) (overlap.1.unique h.1).2

/-- The second slice has the same bytes as the one in `other`. Holding
the first operand fixed still forbids changing the second pointer. -/
theorem wrong_second : ¬ Compare pair compareCall original 0 other 0 2 :=
  fun h => (by decide : original.id ≠ other.id) (overlap.2.1.unique h.2.1).1

theorem emptySlice : Slice data original 3 (n := 0) Fin.elim0 :=
  ⟨by decide,fun i => Fin.elim0 i⟩

theorem one_past_no_read {n : Nat} (positive : 0 < n) (xs : Bytes n) :
    ¬ Slice data original 3 xs := by
  intro s
  have fit : 3 + n ≤ 3 := s.1
  omega

theorem empty_bound : Search (frame 3 0) searchCall original 3 7 0 :=
  ⟨⟨2,rfl,rfl,by decide⟩,⟨3,rfl,rfl,by decide,HEq.rfl⟩,⟨4,rfl,rfl,by decide,HEq.rfl⟩,rfl⟩

theorem empty_charged : LibcPrice.Search compareLib (frame 3 0).integers 0 8 4 1 :=
  LibcPrice.checked_search compareLib ⟨HEq.rfl,.temp _ rfl (by decide)⟩

/-- Releasing the first block and granting the same size again cannot
make the original frame designate any live byte block in the new heap. -/
def replaced := reserve (heap.free original)
def replacement : CDynamicMemoryBlock replaced request := ⟨3,rfl⟩

theorem stale :
    replacement.id ≠ original.id ∧
    ¬ ∃ count, ∃ r : CDynamicMemoryBlock replaced ⟨LibcBuffer.byte,count⟩,
      ∃ start, Search (frame 0 2) searchCall r start 7 2 := by
  refine ⟨by decide,?_⟩
  rintro ⟨count,r,start,⟨slot,actual,held,_⟩,_⟩
  change some (Traversal.ConstVoidPtr,some 2) = some (Traversal.ConstVoidPtr,some slot) at actual
  cases actual
  have eq : original.id = r.id := congrArg Prod.fst (Option.some.inj held)
  have live := r.live
  rw [← eq] at live
  change none = some _ at live
  contradiction

open Tests.CountedSubstitution

/-- The full admission rule distinguishes two live, identically initialized
buffers. Even the reference result and all budgets agree in this case. -/
theorem search_admission :
    SearchUse valid frontSlice (frame 0 2) 7 ∧
    ¬ SearchUse valid twinSlice (frame 0 2) 7 ∧
    ¬ SearchUse valid otherSlice (frame 0 2) 7 ∧
    ¬ SearchUse valid backSlice (frame 0 2) 7 ∧
    ¬ SearchUse valid frontSlice (frame 0 2) 3 :=
  ⟨(search_iff _ _ _ _).mpr bound,fun u => wrong_twin u.arguments,
    fun u => wrong_buffer u.arguments,fun u => wrong_offset u.arguments,
    fun u => wrong_needle u.arguments⟩

theorem overlap_admission :
    ComparisonUse valid frontSlice backSlice pair ∧
    ¬ ComparisonUse valid backSlice frontSlice pair ∧
    ¬ ComparisonUse valid frontSlice otherSlice pair :=
  ⟨(comparison_iff _ _ _ _).mpr overlap,fun u => swapped u.arguments,
    fun u => wrong_second u.arguments⟩

theorem empty_admission : SearchUse valid emptySlice (frame 3 0) 7 :=
  (search_iff _ _ _ _).mpr empty_bound

theorem stale_rejected {count : Int} {ref : CDynamicMemoryBlock replaced ⟨LibcBuffer.byte,count⟩}
    {w : Contents} (ok : ValidContents replaced w) {start : Nat} {xs : Bytes 2}
    (a : Slice w ref start xs) : ¬ SearchUse ok a (frame 0 2) 7 :=
  fun u => stale.2 ⟨_,ref,start,u.arguments⟩

end Tests.ArgumentBinding
