import LeanC.ByteScan
import LeanC.Contract.Activation

/-! Source definitions for bounded read-only traversals. Each admitted
probe determines its actual expression, calling convention, scratch and
result interpretation. No independent signature or cost annotations enter
the registry. -/
namespace LeanC
open BoundedScan

inductive Traversal where
  | search
  | compare

namespace Traversal
abbrev VoidPtr := CPointerType CVoidType
abbrev ConstVoidPtr := CPointerType (CTypeQualificationConst CVoidType)

def scope : Traversal → List Type
  | .search => LibcMemchr.slots
  | .compare => LibcLimits.pairSlots

def expr : (op : Traversal) → CExpr (ScopedDraft op.scope) CInt32Type
  | .search => LibcMemchr.probeExpr
  | .compare => LibcLimits.difference

def formals : Traversal → List Type
  | .search => [ConstVoidPtr,CInt32Type,CUInt64Type]
  | .compare => [ConstVoidPtr,ConstVoidPtr,CUInt64Type]

def params : (op : Traversal) → CVarScope op.formals
  | .search => .cons ConstVoidPtr (.cons CInt32Type (.cons CUInt64Type .nil))
  | .compare => .cons ConstVoidPtr (.cons ConstVoidPtr (.cons CUInt64Type .nil))

def signature (op : Traversal) : Type :=
  match op with
  | .search => CFunctionType search.params false VoidPtr
  | .compare => CFunctionType compare.params false CInt32Type

/-- A comparison retains the first nonzero probe value for the return. -/
def saved : Traversal → Nat
  | .search => 0
  | .compare => 1

variable (op : Traversal)

def count : Fin op.formals.length := ⟨2,by cases op <;> decide⟩

theorem count_type : op.formals.get op.count = CUInt64Type := by cases op <;> rfl

def work := returnTime (scanWork op.expr)
def cells : CellCost := ⟨fun n => (scanCells op.expr).val n + op.saved + op.formals.length⟩
def price (n : Nat) : SourceCosts := SourceCosts.activation (charges op.expr n) op.formals.length

/-- Keep both the body and the complete activation obligations. -/
def context (ctx : ScopedDraft op.scope) :=
  let full := ctx.forActivation op.formals.length
  if op.saved = 0 then full else full.keeping op.saved

def Ready (ctx : Nat → ScopedDraft op.scope) :=
  ∀ n, Admitted (op.context (ctx n)) op.expr n

theorem accepted {ctx : Nat → ScopedDraft op.scope} (h : op.Ready ctx) (n : Nat) :
    (ctx n).requiresCost op.work op.cells ∧ (ctx n).requiresResources (op.price n) := by
  cases op with
  | search => exact ⟨(h n).accepted.2,(h n).additional.2⟩
  | compare => exact ⟨(h n).accepted.2.2,(h n).additional.2⟩

/-- Every visit history pays for its actual probe evaluations. The
abstract envelope ranges over possible probe answers. -/
def usage (n : Nat) : CExpr.Usage := fun t m =>
  ∃ (p : Fin n → Option Unit), ∃ r tr a b, Visits p 0 r tr ∧
    scanUsage op.expr r tr a b ∧ t = a + 1 ∧ m = b + op.saved + op.formals.length

theorem usage_fits (n : Nat) : (op.usage n).Fits (op.work.val n) (op.cells.val n) := by
  have v := complete (n := n) (fun _ => none (α := Unit))
  obtain ⟨x,y,run⟩ := (scan_fits op.expr v).1
  refine ⟨⟨_,_,_,_,_,x,y,v,run,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,_,_,_,path,actual,rfl,rfl⟩
  obtain ⟨t,m⟩ := (scan_fits op.expr path).2 actual
  exact ⟨Nat.succ_le_succ t,Nat.add_le_add_right (Nat.add_le_add_right m _) _⟩

theorem of_visits {A : Type} {n : Nat} {p : Fin n → Option A} {r tr a b}
    (v : Visits p 0 r tr) (run : scanUsage op.expr r tr a b) :
    op.usage n (a+1) (b + op.saved + op.formals.length) := by
  have path := v.map (fun _ => ()) (fun i => (p i).map (fun _ => ())) (by intros; rfl)
  refine ⟨_,_,_,a,b,path,?_,rfl,rfl⟩
  cases r <;> exact run

end Traversal

namespace LibcFunction
abbrev Ready (ctx : Nat → ScopedDraft LibcMemchr.slots) := Traversal.search.Ready ctx
end LibcFunction

namespace LibcDifference
open LeanC.Clight LeanC.Native LeanC.Native.Heap LibcLimits LibcScan

abbrev saving {scope} (ctx : ScopedDraft scope) := ctx.keeping 1
abbrev Ready (ctx : Nat → ScopedDraft pairSlots) := Traversal.compare.Ready ctx
variable {n : Nat} {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨byte,count⟩} {start : Nat} {xs ys : Bytes n}
variable {count' : Int} {other : CDynamicMemoryBlock h ⟨byte,count'⟩} {offset : Nat}
theorem visits (ok : ValidContents h w) (a : Slice w ref start xs) (b : Slice w other offset ys)
    {ctx : Nat → ScopedDraft pairSlots} (paid : Ready ctx) :
    ∃ r tr, Visits (LibcScan.difference xs ys) 0 r tr ∧
      (r.map Prod.snd).getD 0 = memcmp xs ys ∧ tr.length * 2 ≤ n * 2 := by
  obtain ⟨r,run,_,_⟩ := (checked ok a b (paid n)).covers () () trivial
  obtain ⟨_,_,q,v,actual⟩ := run
  have mapped := v.map id (LibcScan.difference xs ys) (by
    intro j hj
    simpa using ((body_iff ok a b _).mp (actual j hj)).symm)
  exact ⟨_,_,mapped,by rw [mapped.spec.1]; rfl,Nat.mul_le_mul_right 2 mapped.count.2⟩

end LibcDifference
end LeanC
