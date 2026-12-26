import LeanC.Contract.ProcedurePair
import LeanC.Procedure
import LeanC.Contract.RecordClientUsage

namespace LeanC

/-- The call inventory follows the probe and both assignment operands
in every possible direction, independent of the actual slice length. -/
def MemoryWriter.collect {A : Type u} (visit : {scope : List Type} → {α : Type} → [IsCType α] →
    CExpr (ScopedDraft scope) α → List A) : MemoryWriter → List A
  | .fill => visit ByteTransfer.fillDst ++ visit LibcMemchr.needle.expr
  | .copy => visit (ByteOffset.dst false) ++ visit (ByteOffset.src false)
  | .move => visit MoveDirection.expr ++ visit (ByteOffset.dst true) ++ visit (ByteOffset.src true) ++
      visit (ByteOffset.dst false) ++ visit (ByteOffset.src false)

namespace MemoryWriter

def procedure (op : MemoryWriter) : Procedure where
  formals := op.formals
  params := op.params
  result := Traversal.VoidPtr
  blockWork := op.bodyWork
  blockCells := op.bodyCells
  calls := op.collect (fun e => exprCalls e)
  nested := op.collect (fun e => exprNested e)
  Outcome _ := Unit
  alternatives _ := .single
  charges {n} _ := op.charges n
  usageAt {n} _ := op.usage n

end MemoryWriter

namespace RecordClient

def procedure : Procedure where
  formals := formals
  params := params
  result := CUInt64Type
  blockWork := blockWork
  blockCells := blockCells
  calls := exprCalls searchCall ++ exprCalls guard ++ exprCalls moveCall ++ exprCalls fillCall
  nested := exprNested searchCall ++ exprNested guard ++ exprNested moveCall ++ exprNested fillCall
  Outcome n := Option (Fin n)
  alternatives := .search
  charges := charges
  usageAt := usage

/-- Admission of the original paths remains mandatory. An arbitrary
context can impose extra conditions on the aggregate publication. -/
structure Publish (ctx : Nat → Local) : Prop where
  ready : Ready ctx
  uniform : ∀ n, (ctx n).requiresResources (procedure.price n)

/-- These definitions must be present at their actual call sites.
A body with the same signature and price alone cannot discharge this. -/
structure Imports where
  searchCtx : Nat → ScopedDraft Traversal.search.scope
  moveCtx : Nat → ScopedDraft MemoryWriter.move.scope
  fillCtx : Nat → ScopedDraft MemoryWriter.fill.scope
  search : Traversal.search.Ready searchCtx
  move : MemoryWriter.move.Ready moveCtx
  fill : MemoryWriter.fill.Ready fillCtx

end RecordClient

namespace Procedure

/-- Derivations that preserve a live prefix and supply its length or address.
Composition keeps the two imports opaque in the caller's expressions. -/
inductive Invocation : Procedure → Route → Type 2 where
  | fill {ctx} (paid : MemoryWriter.fill.Ready ctx) :
      Invocation MemoryWriter.fill.procedure .address
  | record (imports : RecordClient.Imports) {ctx} (paid : RecordClient.Publish ctx) :
      Invocation RecordClient.procedure .count
  | compose {a b : Procedure} {route : Route} (left : Invocation a route) (right : Invocation b .count)
      (p : Pair route) {ctx} (paid : p.Admitted a b ctx) : Invocation (p.body a b) .count

variable {b : Procedure} {route : Route}

theorem Invocation.signature (d : b.Invocation route) : b.signature = Proto route := by
  cases d <;> rfl

theorem fill_cost (n : Nat) :
    MemoryWriter.fill.procedure.work.val n = 3+n*9 ∧
    MemoryWriter.fill.procedure.cells.val n = 4 := by
  have bound := RecordClient.fill_cost n
  change 1+(1+(1+(MemoryWriter.fill.procedure.work.val n+1))) = _ ∧
    max 0 (max 0 (max 0 (MemoryWriter.fill.procedure.cells.val n))) = _ at bound
  omega

theorem Invocation.increasing (d : b.Invocation route) : b.Increasing := by
  induction d with
  | fill =>
    intro i n le
    have := fill_cost i
    have := fill_cost n
    omega
  | record =>
    intro i n le
    change RecordClient.work.val i ≤ RecordClient.work.val n ∧
      RecordClient.cells.val i ≤ RecordClient.cells.val n
    have := RecordClient.cost i
    have := RecordClient.cost n
    omega
  | compose _ _ p _ ha hb => exact p.increasing _ _ ha hb

theorem Invocation.usage_fits (d : b.Invocation route) (n : Nat) :
    (b.usage n).Fits (b.work.val n) (b.cells.val n) := by
  cases d with
  | fill => exact MemoryWriter.fill.procedure.usage_fits n (fun _ => MemoryWriter.fill.usage_fits n)
  | record => exact RecordClient.procedure.usage_fits n (fun found => RecordClient.usage_fits found)
  | compose _ right p _ => exact p.usage_fits _ _ right.increasing n

/-- A procedure description by itself cannot construct a function.
Each derivation fixes the expressions and proves source admission. -/
inductive Prepared : Procedure → Type 2 where
  | transfer (op : MemoryWriter) {ctx} (paid : op.Ready ctx) : Prepared op.procedure
  | threaded {b : Procedure} (d : Invocation b .count) : Prepared b

/-- A routed import still identifies the original executable definition. -/
def Invocation.prepared : {r : Route} → {p : Procedure} → Invocation p r → Prepared p
  | .count, _, d => .threaded d
  | .address, _, .fill paid => .transfer .fill paid

theorem Prepared.usage_fits (proof : b.Prepared) (n : Nat) :
    (b.usage n).Fits (b.work.val n) (b.cells.val n) := by
  cases proof with
  | transfer op _ => exact op.procedure.usage_fits n (fun _ => op.usage_fits n)
  | threaded d => exact d.usage_fits n

end Procedure
end LeanC
