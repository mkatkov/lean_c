import LeanC.Contract.Traversal
import Tests.TestLibcRegisterCount

/-! Recover the contracts, implementation and invocation prices of the
two stored traversals using ordinary checked program lookup. -/
namespace Tests.LibcActivation
open LeanC LeanC.BoundedScan LeanC.Native LeanC.Native.Heap LeanC.Tests.LibcLink
open Tests.LibcRegister LeanC.LibcScan LeanC.LibcLimits

theorem search {ctx : Nat → ScopedDraft LibcMemchr.slots}
    (ready : LibcFunction.Ready ctx) {f : CFunc.{0}}
    (found : programFindFunc declarations searchSite.slot = some f) (n : Nat) :
    CContext.Satisfies (ctx n) ((LibcMemchr.spec n).activation Memchr.params)
      (fun _ _ => False) (LibcMemchr.runs n) ⟨f.declaredTime⟩ ⟨f.declaredMem⟩
      (LibcRegistry.body n) := by
  obtain rfl := programFindFunc_unique found searchFound
  have inner : CContext.Satisfies ((ctx n).forActivation Memchr.formals.length)
      (LibcMemchr.spec n) (fun _ _ => False) (LibcMemchr.runs n)
      (scanWork LibcMemchr.probeExpr) (scanCells LibcMemchr.probeExpr)
      (charges LibcMemchr.probeExpr n) :=
    ⟨LibcMemchr.holds n,(ready n).accepted,(ready n).additional⟩
  exact inner.activation Memchr.params

open LibcDifference in
theorem compare {ctx : Nat → ScopedDraft pairSlots} (ready : LibcDifference.Ready ctx)
    {f : CFunc.{0}} (found : programFindFunc declarations compareSite.slot = some f)
    {n : Nat} {h : CHeap scalarTarget} {w : Contents} {count count' : Int}
    {ref : CDynamicMemoryBlock h ⟨byte,count⟩} {other : CDynamicMemoryBlock h ⟨byte,count'⟩}
    {start off : Nat} {xs ys : Bytes n} (ok : ValidContents h w)
    (a : Slice w ref start xs) (b : Slice w other off ys) :
    CContext.Satisfies (ctx n)
      (((traversalSpec LibcLimits.difference inv (fun _ => LibcScan.difference xs ys)).keeping 1).activation
        compareParams) (fun _ _ => False) (traversals inv (body w ref other start off))
      ⟨f.declaredTime⟩ ⟨f.declaredMem⟩
      (SizedCall.activation LibcLimits.difference compareFormals.length n) := by
  obtain rfl := programFindFunc_unique found compareFound
  exact Traversal.compare.correct ready n ok a b

open LeanC.Clight LeanC.Clight.IntegerModel

theorem search_registered (n : Nat) (fits : InRange .u64 n) :
    searchDecl.AccountedAt (searchBudget n) searchSite.slot n ∧
      ((registered.prices loads n).invoke (LibcRegistry.callerScope compareLib) searchSite).val = n ∧
      Traversal.search.Correct LibcFunction.limitsAt n := by
  have use := LibcPrice.checked_search compareLib
    ((LibcPrice.count_iff compareLib n n fits).mpr rfl)
  obtain ⟨paid,price,correct⟩ := SizedCall.Checked.registered (site := searchSite)
    (op := .search) (ready := LibcFunction.ready) registered searchFound ⟨rfl,rfl,rfl⟩ use
  exact ⟨paid,(congrArg ExactCount.val price).trans (LibcRegistry.body_loads n),correct⟩

theorem compare_registered (n : Nat) (fits : InRange .u64 n) :
    compareDecl.AccountedAt (compareBudget n) compareSite.slot n ∧
      ((registered.prices loads n).invoke compareScope compareSite).val = n * 2 ∧
      Traversal.compare.Correct LibcDifference.limitsAt n := by
  have use := (LibcPrice.comparison_iff n n (n*2+1) fits).mpr ⟨rfl,Nat.le_refl _⟩
  obtain ⟨paid,price,correct⟩ := SizedCall.Checked.registered (site := compareSite)
    (op := .compare) (ready := LibcDifference.ready) registered compareFound ⟨rfl,rfl,rfl⟩ use
  refine ⟨paid,?_,correct⟩
  rw [price]
  exact two_buffers n

/-- Specialize the general lookup guarantee once for the whole family. -/
theorem registered_implementation {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    {op : Traversal} {ctx : Nat → ScopedDraft op.scope} {ready : op.Ready ctx}
    {slot : Nat} (found : programFindFunc p slot = some (.withTraversal op ready)) :
    op.Implements (op.lower ready) := by
  rcases spec.body_lowering found with h | h | h
  · obtain ⟨_,_,_,_,_,_,_,eq,_⟩ := h; cases eq
  · obtain ⟨_,_,_,_,_,_,eq,_⟩ := h; cases eq
  · exact h

/-- Both the global program theorem and the linked image refer to the
same implementations. -/
theorem implemented :
    searchDecl.CallLowering declarations ∧ compareDecl.CallLowering declarations ∧
    Native.checkedImport (linked LibcFunction.ready LibcDifference.ready)
      (key searchSite) LibcFunction.prototype = some (Traversal.search.lower LibcFunction.ready) ∧
    Native.checkedImport (linked LibcFunction.ready LibcDifference.ready)
      (key compareSite) LibcMemcmp.prototype = some (Traversal.compare.lower LibcDifference.ready) := by
  have bodies := exports LibcFunction.ready LibcDifference.ready
  exact ⟨registered_implementation registered searchFound,
    registered_implementation registered compareFound,bodies.2,bodies.1⟩

end Tests.LibcActivation
