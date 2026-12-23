import LeanC.Contracts

/-! Source-only audit of the representation at 8011edc. The first result
describes a limitation of the current constructors. Retire it in favor of
a positive example when a stored caller can accept parameters. -/
namespace Tests.BackendBoundary

open LeanC LeanC.Contracts LeanC.Native.Heap

/-- A stored function can take parameters or call other definitions.
No currently executable entry has both formals and a recorded call. -/
theorem calls_or_parameters_empty {f : CFunc.{u}} (ok : f.Executable) :
    f.calls = [] ∨ f.parameters = [] := by
  cases ok with
  | caller | computed | steps => exact .inr rfl
  | traversal => left; cases ‹Traversal› <;> rfl
  | @parameters _ _ _ _ _ _ b _ => exact .inl b.term.no_calls
  | @defined _ _ _ _ _ _ body =>
    left
    cases body with
    | @integer _ _ _ _ _ _ _ tree _ => exact tree.no_calls
    | @scalar _ _ _ _ _ a _ => exact a.term.no_calls
    | @floating _ _ _ e _ _ tree ready =>
      change exprCalls e = []
      clear ready
      induction tree with
      | scalar t => exact t.no_calls
      | tern g _ _ l r => simp only [exprCalls,g.no_calls,l,r,List.append_nil]

/-- In particular the checked search client cannot be registered with
the search formals while preserving its call edge. -/
theorem no_stored_search_caller {prog : CProgram.{u}} (checked : ProgramMeetsSpec prog)
    {slot : Nat} {f : CFunc.{u}} (found : programFindFunc prog slot = some f)
    (formals : f.parameters = Traversal.search.formals) : f.calls = [] :=
  (calls_or_parameters_empty (checked.definition found)).resolve_right (by rw [formals]; simp [Traversal.formals])

/-- The source observation model accepts a supplied result value. It
is invariant under renaming the consumer slot. A lowering rule still
has to establish which slot receives this value and that it survives. -/
theorem consumer_slot_rename {scope slots : List Type}
    (p : CVarRef (ScopedDraft scope) Traversal.VoidPtr)
    (q : CVarRef (ScopedDraft slots) Traversal.VoidPtr)
    {h : CHeap scalarTarget} (w : Contents) {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) {n : Nat} (xs : LibcScan.Bytes n) (needle : Int) :
    GuardedRead.runs w ref start xs needle p = GuardedRead.runs w ref start xs needle q := by
  have rename {loc z reads} :
      GuardedRead.Eval w ref p (GuardedRead.expr p) loc z reads ↔
      GuardedRead.Eval w ref q (GuardedRead.expr q) loc z reads := by
    constructor <;> intro ev <;> cases ev with
    | null => exact .null
    | load read range => exact .load read range
  funext r
  simp only [GuardedRead.runs,rename]

end Tests.BackendBoundary
