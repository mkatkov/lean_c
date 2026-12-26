import LeanC.Contract.Procedure
import LeanC.Contract.FillSemantics

/-! Recover the contract and its admitting context from the same
construction that supplies the procedure's calls and charges. -/
namespace LeanC.Procedure.Invocation
open LeanC.Native.Heap LeanC.LibcBuffer LeanC.LibcScan
open LeanC.ProcedureSequence

variable {b : Procedure} {route : Route} {h : CHeap scalarTarget} {dn : Int} {n : Nat}

def scope : {b : Procedure} → {route : Route} → b.Invocation route → List Type
  | _, _, .record .. => RecordClient.scope
  | _, _, .fill .. => MemoryWriter.fill.scope
  | _, _, .compose _ _ p _ => p.globals ++ RecordClient.formals

def context : {b : Procedure} → {route : Route} → (d : b.Invocation route) → Nat → ScopedDraft d.scope
  | _, _, .record _ (ctx := ctx) _ => ctx
  | _, _, .fill (ctx := ctx) _ => ctx
  | _, _, .compose _ _ _ (ctx := ctx) _ => ctx

def semantics : {b : Procedure} → {route : Route} → b.Invocation route → Semantics
  | _, _, .record .. => ProcedureSequence.record
  | _, _, .fill .. => ProcedureSequence.fill
  | _, _, .compose a b p _ => (a.semantics.adapt p.before).seq (b.semantics.adapt p.after)

/-- A pointer-returning stage adapts the writer to a length-preserving
slice transformation. Its original execution still identifies the returned
address, the exact post-state and every store in the normalized history. -/
theorem address_result (d : b.Invocation .address) {start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n}
    {r : Contracts.Run Int Nat Contents History} (run : d.semantics.runs ref start xs r) :
    r.result = n ∧ ∃ ptr log,
      MemoryWriter.fillRuns r.initial ref start n r.input ⟨(),r.initial,ptr,r.final,log⟩ ∧
      ptr = (ref.id,start) ∧ r.history = [([],log)] := by
  cases d with
  | fill => exact ⟨fill_length run,fill_result run⟩

theorem admitted (d : b.Invocation route) (n : Nat) :
    (d.context n).requiresCost b.work b.cells ∧
    (d.context n).requiresResources (b.price n) := by
  cases d with
  | fill paid => exact paid.accepted n
  | record _ paid => exact ⟨(paid.ready n).accepted.2,paid.uniform n⟩
  | compose _ _ _ paid => exact ⟨(paid.accepted n).2,paid.uniform n⟩

/-- Use the behavior requested by a caller, with the provider's own
derived budgets and publication price. Refinement cannot discharge any
of the provider's context obligations. -/
theorem satisfies_of_implements (d : b.Invocation route) {required : Semantics}
    (sub : d.semantics.Implements required)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :
    CContext.Satisfies (d.context n) (required.spec b.work b.cells ref start xs)
      writes (d.semantics.runs ref start xs) b.work b.cells (b.price n) :=
  ⟨(d.semantics.implements_iff_holds required b.work b.cells).mp sub ref start xs,
    (d.admitted n).1,(d.admitted n).2⟩

theorem satisfies (d : b.Invocation route)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :
    CContext.Satisfies (d.context n) (d.semantics.spec b.work b.cells ref start xs)
      writes (d.semantics.runs ref start xs) b.work b.cells (b.price n) :=
  d.satisfies_of_implements (required := d.semantics) (fun r => r) ref start xs

theorem deterministic (d : b.Invocation route) : d.semantics.Deterministic := by
  induction d with
  | fill => exact fill_deterministic
  | record => exact record_deterministic
  | compose _ _ p _ left right => exact Semantics.Deterministic.seq (left.adapt p.before) (right.adapt p.after)

/-- Publish determinacy through the ordinary extension mechanism. -/
theorem satisfies_deterministic (d : b.Invocation route)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :
    CContext.Satisfies (d.context n)
      ((d.semantics.spec b.work b.cells ref start xs).extend (fun rs => Contracts.Determines rs id))
      writes (d.semantics.runs ref start xs) b.work b.cells (b.price n) :=
  CContext.satisfies_extend_iff.mpr ⟨d.satisfies ref start xs,d.deterministic ref start xs⟩

end LeanC.Procedure.Invocation
