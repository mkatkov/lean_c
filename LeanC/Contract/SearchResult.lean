import LeanC.Contract.Counted
import LeanC.Contract.SearchObservation

namespace LeanC
open BoundedScan Clight Clight.IntegerModel Native Native.Heap LibcScan

variable {n : Nat} {h : CHeap scalarTarget} {w : Contents} {count needle : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {start : Nat} {xs : Bytes n}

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
