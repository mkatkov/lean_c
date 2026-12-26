import LeanC.MemoryWriter
import LeanC.Contract.CallSite
import LeanC.Contract.RecordSetup

/-! A caller of the published memory operations. A returned pointer
can be located by comparing it with the live source addresses. Even on
a very long slice this requires no representable pointer difference. -/
namespace LeanC.RecordClient
open LeanC.Contracts LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Heap
open LeanC.LibcScan
open LeanC.LibcDifference (Slice)
open LeanC.CResource
open LeanC.Traversal (VoidPtr ConstVoidPtr)
open LeanC.ConsumeRecord (remaining)

abbrev formals := [VoidPtr,CInt32Type,CUInt64Type]
def params : CVarScope formals :=
  .cons VoidPtr (.cons CInt32Type (.cons CUInt64Type .nil))
def signature := CFunctionType params false CUInt64Type

abbrev globals := [Traversal.compare.signature,Traversal.search.signature,
  MemoryWriter.fill.signature,MemoryWriter.copy.signature,MemoryWriter.move.signature]

/-- The same caller root is viewed as writable at slot 5 and read-only
at slot 6. Slot 9 holds the suffix on a hit, slot 10 the search result. -/
abbrev scope := globals ++ [VoidPtr,ConstVoidPtr,CInt32Type,CUInt64Type,ConstVoidPtr,VoidPtr]
abbrev Local := ScopedDraft scope
abbrev Arg {ts : List Type} (ps : CVarScope ts) :=
  (i : Fin ts.length) → @CExpr Local _ (ts.get i) (ps.witnessAt i)

def searchArgs : Arg Traversal.search.params
  | ⟨0,_⟩ => (show CExpr Local ConstVoidPtr from .var ⟨6,rfl⟩)
  | ⟨1,_⟩ => (show CExpr Local CInt32Type from .var ⟨7,rfl⟩)
  | ⟨2,_⟩ => (show CExpr Local CUInt64Type from .var ⟨8,rfl⟩)

def moveArgs : Arg MemoryWriter.move.params
  | ⟨0,_⟩ => (show CExpr Local VoidPtr from .var ⟨5,rfl⟩)
  | ⟨1,_⟩ => (show CExpr Local ConstVoidPtr from .var ⟨9,rfl⟩)
  | ⟨2,_⟩ => (show CExpr Local CUInt64Type from .var ⟨8,rfl⟩)

def fillArgs : Arg MemoryWriter.fill.params
  | ⟨0,_⟩ => (show CExpr Local VoidPtr from .var ⟨5,rfl⟩)
  | ⟨1,_⟩ => (show CExpr Local CInt32Type from .var ⟨7,rfl⟩)
  | ⟨2,_⟩ => (show CExpr Local CUInt64Type from .var ⟨8,rfl⟩)

def searchCall : CExpr Local VoidPtr :=
  .invoke (params := Traversal.search.params) ⟨1,rfl⟩ searchArgs
    Traversal.search.work.val Traversal.search.cells.val
def moveCall : CExpr Local VoidPtr :=
  .invoke (params := MemoryWriter.move.params) ⟨4,rfl⟩ moveArgs
    MemoryWriter.move.work.val MemoryWriter.move.cells.val
def fillCall : CExpr Local VoidPtr :=
  .invoke (params := MemoryWriter.fill.params) ⟨2,rfl⟩ fillArgs
    MemoryWriter.fill.work.val MemoryWriter.fill.cells.val

def guard : CExpr Local CInt32Type :=
  .unop CNotOp.not (.var (⟨10,rfl⟩ : CVarRef Local VoidPtr))

def searchSite : CallSite := ⟨1,Traversal.search.signature,Traversal.search.work.val,
  Traversal.search.cells.val⟩
def moveSite : CallSite := ⟨4,MemoryWriter.move.signature,MemoryWriter.move.work.val,
  MemoryWriter.move.cells.val⟩
def fillSite : CallSite := ⟨2,MemoryWriter.fill.signature,MemoryWriter.fill.work.val,
  MemoryWriter.fill.cells.val⟩

/-- A miss and the instant before the clear both save the current count.
The callee's returned pointer is never substituted for the caller's root. -/
def price {R : Type} [CResourceType R] [CResource R] (assign : RecordSetup.Assign R)
    (search nullTest locate move clear : R) :=
  let save := RecordSetup.onMiss assign
  seqCombine search (seqCombine nullTest
    (branchCombine save (seqCombine locate (RecordSetup.onHit assign (seqCombine move save) clear))))

def blockWork : StepCost :=
  price (fun lhs rhs => IterationCost.bodyWork lhs rhs)
    (searchCall.resource CExpr.work) (guard.resource CExpr.work)
    (BoundedScan.scanWork MoveDirection.expr) (moveCall.resource CExpr.work)
    (fillCall.resource CExpr.work)

/-- Saved search root, cursor/cut, suffix pointer, result and a writable
root. The caller's three formals remain live in addition to these slots. -/
def blockCells : CellCost :=
  let peak := price (fun lhs rhs => IterationCost.bodyCells lhs rhs)
    (searchCall.resource CExpr.scratch) (guard.resource CExpr.scratch)
    (BoundedScan.scanCells MoveDirection.expr) (moveCall.resource CExpr.scratch)
    (fillCall.resource CExpr.scratch)
  ⟨fun n => peak.val n + 5⟩

def work := returnTime blockWork
def cells : CellCost := ⟨fun n => blockCells.val n + formals.length⟩

variable {n : Nat}

/-- Each invocation has its own extent. A miss makes no writing call.
No common price is assumed for arbitrary source resource algebras. -/
def charges (found : Option (Fin n)) : SourceCosts := fun model =>
  let assign := @RecordSetup.assignmentCharge _ _ _ model
  let search := SizedCall.useCost searchCall searchSite rfl Traversal.search.price n model
  let nullTest := guard.operationCharges none model
  match found with
  | none => seqCombine search (seqCombine nullTest (branchCombine (RecordSetup.onMiss assign) zero))
  | some i => price assign search nullTest (BoundedScan.charges MoveDirection.expr n model)
      (SizedCall.useCost moveCall moveSite rfl MemoryWriter.move.price (remaining i) model)
      (SizedCall.useCost fillCall fillSite rfl MemoryWriter.fill.price (i.val+1) model)

def activation (found : Option (Fin n)) : SourceCosts := SourceCosts.activation (charges found) formals.length

def setup (ctx : Local) : ScopedDraft RecordSetup.scope := {ctx with}
def allowed (ctx : Local) : RecordSetup.Assign Prop :=
  fun lhs rhs => CExpr.ResourceProof (setup ctx) lhs (storeRhs rhs)

structure Admitted (ctx : Local) (n : Nat) : Prop where
  search : CExpr.ResourceProof ctx searchCall
  test : CExpr.ResourceProof ctx guard
  locate : 0 < n → BoundedScan.Admitted ({ctx with} : ScopedDraft ByteOffset.scope)
    MoveDirection.expr n
  prepare : 0 < n → RecordSetup.beforeMove And (allowed ctx)
  move : 0 < n → CExpr.ResourceProof ctx moveCall
  clear : 0 < n → RecordSetup.beforeClear And (allowed ctx)
  fill : 0 < n → CExpr.ResourceProof ctx fillCall
  save : RecordSetup.onMiss (allowed ctx)
  searchPrice : ctx.coversCall scope searchSite (Traversal.search.price n)
  movePrice : ∀ i : Fin n, ctx.coversCall scope moveSite (MemoryWriter.move.price (remaining i))
  fillPrice : ∀ i : Fin n, ctx.coversCall scope fillSite (MemoryWriter.fill.price (i.val+1))
  accepted : (ctx.forActivation formals.length).requiresCost blockWork blockCells
  additional : ∀ found : Option (Fin n),
    (ctx.forActivation formals.length).requiresResources (charges found)

def Ready (ctx : Nat → Local) := ∀ n, Admitted (ctx n) n

theorem accepted {ctx : Nat → Local} (paid : Ready ctx) (found : Option (Fin n)) :
    (ctx n).requiresCost work cells ∧ (ctx n).requiresResources (activation found) :=
  ⟨(paid n).accepted.2,((paid n).additional found).2⟩

end LeanC.RecordClient
