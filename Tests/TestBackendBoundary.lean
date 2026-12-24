import LeanC.Contracts

/-! Source-only audit of the call sites reachable from parameterized
definitions. Check each occurrence against its actual provider. -/
namespace Tests.BackendBoundary

open LeanC LeanC.Contracts LeanC.Native.Heap

theorem parameterized_site {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    {gs ts : List Type} {α : Type} [IsCType α] {body : LocalBinding.Body gs ts α CInt32Type}
    {proof : CFunc.Binding.{u} body} {slot : Nat}
    (found : programFindFunc p slot = some (.withBinding body proof))
    (s : CallSite) (used : s ∈ body.calls) :
    programFindFunc p s.slot = some (proof.provider s.slot) ∧
      (proof.provider s.slot).sourceCharges = some (proof.activation s.slot) :=
  ⟨spec.linked _ (List.mem_of_getElem? found) s used,proof.price _⟩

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
