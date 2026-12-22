import LeanC.Contract.SizedCall
import LeanC.Program

/-! Recover the source semantics and size convention from a stored traversal.
The caller chooses the model and budget. The definition fixes the count
operand, the result interpretation and every activation charge. -/
namespace LeanC
open BoundedScan Native Native.Heap LibcScan LibcDifference

namespace Traversal

def Correct (op : Traversal) (ctx : Nat → ScopedDraft op.scope) (n : Nat) : Prop :=
  match op with
  | .search =>
    ∀ {h : CHeap scalarTarget} {count : Int}
      (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n) {start},
      start + n ≤ count.toNat →
      CContext.Satisfies (ctx n)
        ((traversalSpec search.expr (LibcLoop.inv xs) (matchByte xs)).activation search.params)
        (fun _ _ => False) (traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start))
        search.work search.cells (search.price n)
  | .compare =>
    ∀ {h : CHeap scalarTarget} {w : Contents} {count count' : Int}
      {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
      {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩}
      {start off : Nat} {xs ys : Bytes n},
      ValidContents h w → Slice w ref start xs → Slice w other off ys →
      CContext.Satisfies (ctx n)
        (((traversalSpec compare.expr inv (fun _ => LibcScan.difference xs ys)).keeping 1).activation
          compare.params) (fun _ _ => False) (traversals inv (body w ref other start off))
        compare.work compare.cells (compare.price n)

theorem correct (op : Traversal) {ctx : Nat → ScopedDraft op.scope} (ready : op.Ready ctx)
    (n : Nat) : op.Correct ctx n := by
  cases op with
  | search =>
    intro h count ref xs start fits
    exact (LibcLoop.checked ref xs fits (ready n)).activation search.params
  | compare =>
    intro h w count count' ref other start off xs ys ok a b
    exact (CContext.Satisfies.keeping (slots := 1) (ctx := (ctx n).forActivation 3)
      (LibcDifference.checked ok a b (ready n))).activation compare.params

end Traversal

open Clight SizedCall

/-- At an actual use, the count and coverage must concern the same
invocation as the registered body. A price lookup alone supplies neither. -/
theorem SizedCall.Checked.registered {scope : List Type} {α : Type} [IsCType α]
    {ctx : ScopedDraft scope} {call : CExpr (ScopedDraft scope) α} {site : CallSite}
    {term : IntegerTerm (ScopedDraft scope) (.fixed .u64)} {env : IntegerBindings}
    {n time cells : Nat} {R : Type} [CResourceType R] [CResource R]
    {model : SourceCharges R} {law : SourceLaw R} {limit : R}
    {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    {op : Traversal} {limits : Nat → ScopedDraft op.scope} {ready : op.Ready limits}
    (found : programFindFunc p site.slot = some (.withTraversal op ready))
    (same : funcMatchesCall (CFunc.withTraversal.{u} op ready)
      site.signature site.declaredTime site.declaredMem)
    (use : Checked ctx call site op.price op.count.val term env n time cells model law limit) :
    let f := CFunc.withTraversal.{u} op ready
    f.AccountedAt (budget ctx site op.price n time cells model law limit) site.slot n ∧
      (spec.prices model n).invoke scope site = op.price n model ∧ op.Correct limits n := by
  intro f
  have eq : (⟨site.slot,f.signature,f.declaredTime,f.declaredMem⟩ : CallSite) = site := by
    rw [same.1,same.2.1,same.2.2]
  refine ⟨?_,?_,op.correct ready n⟩
  · change (budget ..).coversCall scope ⟨site.slot,f.signature,f.declaredTime,f.declaredMem⟩ (op.price n)
    rw [eq]
    exact use.covered
  · have price := spec.lookupPrice model n found .traversal scope
    rw [eq] at price
    exact price

end LeanC
