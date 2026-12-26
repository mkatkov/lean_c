import LeanC.Traversal
import LeanC.Contract.MoveDirection

/-! Source admission for byte-writing activations. The parameter holding
the original destination survives the loop and supplies the return value. -/
namespace LeanC

inductive MemoryWriter where
  | fill
  | copy
  | move
  deriving DecidableEq

namespace MemoryWriter
open Traversal ByteTransfer

def scope : MemoryWriter → List Type
  | .fill => LibcBuffer.scope
  | .copy | .move => ByteOffset.scope

def formals : MemoryWriter → List Type
  | .fill => [VoidPtr,CInt32Type,CUInt64Type]
  | .copy | .move => [VoidPtr,ConstVoidPtr,CUInt64Type]

def params : (op : MemoryWriter) → CVarScope op.formals
  | .fill => .cons VoidPtr (.cons CInt32Type (.cons CUInt64Type .nil))
  | .copy | .move => .cons VoidPtr (.cons ConstVoidPtr (.cons CUInt64Type .nil))

def bodyWork : MemoryWriter → StepCost
  | .fill => IterationCost.work fillDst LibcMemchr.needle.expr
  | .copy => IterationCost.work (ByteOffset.dst false) (ByteOffset.src false)
  | .move => MoveDirection.work

def bodyCells : MemoryWriter → CellCost
  | .fill => IterationCost.cells fillDst LibcMemchr.needle.expr
  | .copy => IterationCost.cells (ByteOffset.dst false) (ByteOffset.src false)
  | .move => MoveDirection.cells

def charges : MemoryWriter → Nat → SourceCosts
  | .fill => IterationCost.charges fillDst LibcMemchr.needle.expr
  | .copy => IterationCost.charges (ByteOffset.dst false) (ByteOffset.src false)
  | .move => MoveDirection.charges

def Admitted : (op : MemoryWriter) → ScopedDraft op.scope → Nat → Prop
  | .fill, ctx, n => IterationCost.Admitted ctx fillDst LibcMemchr.needle.expr n
  | .copy, ctx, n => IterationCost.Admitted ctx (ByteOffset.dst false) (ByteOffset.src false) n
  | .move, ctx, n => MoveDirection.Admitted ctx n

variable (op : MemoryWriter)

def signature := CFunctionType op.params false VoidPtr
def count : Fin op.formals.length := ⟨2,by cases op <;> decide⟩
theorem count_type : op.formals.get op.count = CUInt64Type := by cases op <;> rfl

def work := returnTime op.bodyWork
def cells : CellCost := ⟨fun n => op.bodyCells.val n + op.formals.length⟩
def price (n : Nat) : SourceCosts := SourceCosts.activation (op.charges n) op.formals.length

structure Ready (ctx : Nat → ScopedDraft op.scope) : Prop where
  body : ∀ n, op.Admitted (ctx n) n
  accepted : ∀ n, (ctx n).requiresCost op.work op.cells ∧ (ctx n).requiresResources (op.price n)

/-- A direction probe can stop at any visited offset or exhaust the
source. The chosen branch must use that same result. -/
def bodyUsage : MemoryWriter → Nat → CExpr.Usage
  | .fill => IterationCost.usage fillDst LibcMemchr.needle.expr
  | .copy => IterationCost.usage (ByteOffset.dst false) (ByteOffset.src false)
  | .move => fun n t m => ∃ p : Fin n → Option Unit, ∃ r tr,
      BoundedScan.Visits p 0 r tr ∧ MoveDirection.usage r tr t m

theorem bodyUsage_fits (n : Nat) :
    (op.bodyUsage n).Fits (op.bodyWork.val n) (op.bodyCells.val n) := by
  cases op with
  | fill => exact IterationCost.usage_fits _ _ _
  | copy => exact IterationCost.usage_fits _ _ _
  | move =>
    have v := BoundedScan.complete (n := n) (fun _ => none (α := Unit))
    obtain ⟨a,b,path⟩ := (MoveDirection.usage_fits v).1
    refine ⟨⟨a,b,fun _ => none,_,_,v,path⟩,?_⟩
    rintro _ _ ⟨_,_,_,visits,run⟩
    exact (MoveDirection.usage_fits visits).2 run

def usage (n : Nat) : CExpr.Usage := fun t m =>
  ∃ a b, op.bodyUsage n a b ∧ t = a+1 ∧ m = b+op.formals.length

theorem usage_fits (n : Nat) : (op.usage n).Fits (op.work.val n) (op.cells.val n) := by
  obtain ⟨⟨a,b,path⟩,fits⟩ := op.bodyUsage_fits n
  refine ⟨⟨_,_,_,_,path,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,run,rfl,rfl⟩
  exact ⟨Nat.succ_le_succ (fits run).1,Nat.add_le_add_right (fits run).2 _⟩

end MemoryWriter
end LeanC
