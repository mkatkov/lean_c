import LeanC.Contract.BindingPrices
import Tests.TestLocalSearch

/-! Does the quotation used to construct the caller survive replacement
by the joint registry's prices, including the actual count? -/
namespace Tests.LocalSearch
open LeanC LeanC.LibcLimits Tests.LibcRegister Tests.SearchBudget

/-- The provider and the count convention are shared by both clients.
All model charges outside the call itself retain their own scopes. -/
theorem installedPrice {R : Type} [CResourceType R] [CResource R]
    (base : SourceCharges R) (n : Nat) {use : Consumer}
    (single : (body use).calls = [searchSite]) :
    (body use).charges (registered.prices base n) =
      (body use).charges (SizedCall.quote searchSite.slot Traversal.search.price id n base) := by
  have same := (body use).usingProvider_eq registered base n searchFound single
    (activation := Traversal.search.price) rfl
  exact same.symm.trans ((body use).usingProvider_quote single Traversal.search.price n base)

/-- One dispatch, at most n probe loads, and one additional possible
consumer load only in the guarded client. -/
theorem installedLoads (n : Nat) :
    (read.charges (registered.prices loads n)).val = n+2 ∧
    (test.charges (registered.prices loads n)).val = n+1 := by
  rw [installedPrice loads n same_binding.2.1,installedPrice loads n same_binding.2.2.1]
  exact ⟨(costs n).2.2.1,(costs n).2.2.2.2.2⟩

/-- A quote at size zero cannot cover even one more byte of input. -/
theorem rejectsZeroSize (n : Nat) :
    ¬ (read.charges (registered.prices loads (n+1))).val ≤ (read.charges (prices 0)).val ∧
    ¬ (test.charges (registered.prices loads (n+1))).val ≤ (test.charges (prices 0)).val := by
  rw [(installedLoads _).1,(installedLoads _).2,(costs 0).2.2.1,(costs 0).2.2.2.2.2]
  omega

open LeanC.Contracts LeanC.Native.Heap LeanC.LibcScan Tests.CountedSubstitution

/-- The measured count is recovered from the admitted call itself.
Every evaluation of this argument in the same frame selects the same
registry price and satisfies the complete enclosing budget. -/
theorem installedAtCount {h : CHeap scalarTarget} {w : Contents}
    {count needle : Int} {start n t s cap : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {frame : Arguments.Frame} {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}
    (inv : SearchUse ok a frame needle) {use : Consumer}
    (single : (body use).calls = [searchSite]) (paid : (body use).Paid (ctx n t s cap)) :
    ∃ term, SizedCall.argument (body use).first Traversal.search.count.val term frame.integers n ∧
      ∀ m, SizedCall.argument (body use).first Traversal.search.count.val term frame.integers m →
        m = n ∧ (body use).work.val m ≤ t ∧ (body use).cells.val m ≤ s ∧
          ((body use).charges (registered.prices loads m)).val ≤ cap := by
  obtain ⟨term,charged⟩ := inv.charged
  refine ⟨term,charged.count,?_⟩
  intro m measured
  obtain rfl := SizedCall.argument.unique measured charged.count
  obtain ⟨standard,additional⟩ := (body use).accepted paid
  refine ⟨rfl,standard.2.1,standard.2.2,?_⟩
  rw [installedPrice loads _ single]
  exact additional.2

end Tests.LocalSearch
