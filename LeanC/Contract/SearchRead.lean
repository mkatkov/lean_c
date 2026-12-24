import LeanC.Contract.SearchResult
import LeanC.Contract.GuardedRead

/-! The saved pointer is the output of one search. The two history
components record the callee's relative visits and the consumer's
absolute byte offsets in the same live allocation. -/
namespace LeanC.Contracts.GuardedRead

open BoundedScan Clight Clight.IntegerModel Native.Heap LibcScan Counted

variable {slots : List Type} {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {p : CVarRef (ScopedDraft slots) Traversal.VoidPtr}

variable {n start : Nat} {xs : Bytes n} {needle : Int}
variable {scope : List Type} {call : CExpr (ScopedDraft scope) Traversal.VoidPtr}

variable {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}
    {prog : CProgram.{u}} {site : CallSite} {ctx : ScopedDraft scope}
    {required : Contract Unit (Option (Fin n × Unit)) Int Empty (List Nat)}
    {frame : Arguments.Frame} {t m : Nat} {R : Type} [CResourceType R] [CResource R]
    {model : SourceCharges R} {law : SourceLaw R} {limit : R}

/-- The continuation needs only the first hit, preservation of the
needle and a visit cap. All three follow from the client's import. -/
theorem search
    (use : VerifiedInvocation prog site (Source.search ok a) required frame needle ctx
      call t m model law limit)
    (post : ∀ r s, required.ensures () needle r s → First (matchByte xs needle) 0 r ∧ s = needle)
    (visits : ∀ r, required.history r → r.history.length ≤ n)
    {time space : Nat} {cap : R}
    (paid : Paid (SizedCall.budget ctx site Traversal.search.price n time space model law cap) call p) :
    CContext.Satisfies (SizedCall.budget ctx site Traversal.search.price n time space model law cap)
      (spec start xs needle call p) (fun _ _ => False) (runs w ref start xs needle p)
      (work call p) (cells call p) (charges call p) := by
  have first := fun r s e => (post r s e).1
  have holds := use.published.holds
  refine ⟨⟨?_,fun _ run => run.1,?_,fun _ _ _ h => h.elim,?_,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by intro _ h; cases h⟩,paid.accepted,paid.additional⟩
  · rintro ⟨⟩ c same
    change c = needle at same
    subst c
    obtain ⟨result,state,trace,run,returned,_⟩ := use.searchResult first
    exact ⟨⟨(),needle,_,state,trace,_⟩,⟨rfl,result,run,
      (eval_iff ok a returned).mpr ⟨rfl,rfl⟩⟩,rfl,rfl⟩
  · rintro ⟨_,c,z,s,tr⟩ ⟨same,r,run,ev⟩
    change c = needle at same
    subst c
    have eq := (use.searchResult_of_run first run).1
    exact ⟨((eval_iff ok a eq).mp ev).1,(post _ _ (holds.ensures _ run)).2⟩
  · rintro ⟨_,c,z,s,tr⟩ ⟨same,r,run,ev⟩
    change c = needle at same
    subst c
    have eq := (use.searchResult_of_run first run).1
    exact ⟨visits _ (holds.history _ run),((eval_iff ok a eq).mp ev).2⟩

end LeanC.Contracts.GuardedRead
