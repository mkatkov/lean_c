import LeanC.Contract.Counted

/-! A first-hit postcondition determines the returned index even if
the caller places no conditions on the visit history. At a hit the
original slice justifies a read in that allocation generation. -/
namespace LeanC
open BoundedScan Clight Clight.IntegerModel Native Native.Heap LibcScan

variable {n : Nat}

theorem BoundedScan.First.unique {A : Type} {p : Fin n → Option A} {start : Nat}
    {x y : Option (Fin n × A)} (a : First p start x) (b : First p start y) : x = y := by
  rcases x with _ | ⟨i,u⟩ <;> rcases y with _ | ⟨j,v⟩
  · rfl
  · exact absurd ((a j b.1).symm.trans b.2.1) (by simp)
  · exact absurd ((b i a.1).symm.trans a.2.1) (by simp)
  · rcases Nat.lt_trichotomy i.val j.val with lt|eq|gt
    · exact absurd ((b.2.2 i a.1 lt).symm.trans a.2.1) (by simp)
    · obtain rfl := Fin.ext eq
      rw [Option.some.inj (a.2.1.symm.trans b.2.1)]
    · exact absurd ((a.2.2 j b.1 gt).symm.trans b.2.1) (by simp)

theorem BoundedScan.First.eq_scan {A : Type} {p : Fin n → Option A}
    {result : Option (Fin n × A)} (first : First p 0 result) :
    result = scan p 0 :=
  first.unique (complete p).spec.2.1

variable {h : CHeap scalarTarget} {w : Contents} {count needle : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {start : Nat} {xs : Bytes n}

/-- A hit selects a strictly in-bounds, initialized byte on the original
live block. The needle is compared after conversion to unsigned char. -/
theorem LibcDifference.Slice.read_hit (a : LibcDifference.Slice w ref start xs)
    {i : Fin n} (hit : memchr xs needle = some i) :
    start + i.val < count.toNat ∧
    read? w ref (start + i.val : Nat) = some (convertInt .u8 needle) := by
  have atHit := located xs needle
  rw [hit] at atHit
  have inside := Nat.lt_of_lt_of_le (Nat.add_lt_add_left i.isLt start) a.1
  exact ⟨inside,read_some.mpr ⟨⟨_,inside⟩,rfl,(a.2 i).trans (congrArg some atHit.1)⟩⟩

namespace Contracts.Counted
variable {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}
    {scope : List Type} {α : Type} [IsCType α]
    {p : CProgram.{u}} {site : CallSite}
    {required : Contract Unit (Option (Fin n × Unit)) Int Empty (List Nat)}
    {frame : Arguments.Frame} {ctx : ScopedDraft scope} {call : CExpr (ScopedDraft scope) α}
    {time cells : Nat} {R : Type} [CResourceType R] [CResource R]
    {model : SourceCharges R} {law : SourceLaw R} {limit : R}
    (use : VerifiedInvocation p site (Source.search ok a) required frame needle ctx
      call time cells model law limit)
    (post : ∀ r s, required.ensures () needle r s → First (matchByte xs needle) 0 r)

include use post

/-- Every permitted run at the saved needle gives the same answer.
The caller only needs to project the first-hit guarantee from its contract. -/
theorem VerifiedInvocation.searchResult_of_run {result state history}
    (run : traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
      ⟨(),needle,result,state,history⟩) :
    result.map Prod.fst = memchr xs needle ∧
    ∀ i, result.map Prod.fst = some i → start + i.val < count.toNat ∧
      read? w ref (start + i.val : Nat) = some (convertInt .u8 needle) := by
  have first := post result state (use.published.holds.ensures _ run)
  have eq : result.map Prod.fst = memchr xs needle := congrArg (Option.map Prod.fst) first.eq_scan
  exact ⟨eq,fun _ hit => a.read_hit (eq.symm.trans hit)⟩

/-- Source admission supplies a run at the actual entry. -/
theorem VerifiedInvocation.searchResult :
    ∃ result state history, traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
      ⟨(),needle,result,state,history⟩ ∧
    result.map Prod.fst = memchr xs needle ∧
    ∀ i, result.map Prod.fst = some i → start + i.val < count.toNat ∧
      read? w ref (start + i.val : Nat) = some (convertInt .u8 needle) := by
  obtain ⟨⟨_,s,r,t,tr⟩,run,_,eq⟩ := use.guarantees.2.1
  change s = needle at eq
  subst s
  exact ⟨r,t,tr,run,use.searchResult_of_run post run⟩

end Contracts.Counted
end LeanC
