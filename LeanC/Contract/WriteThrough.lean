import LeanC.ScalarConstruction
import LeanC.OperationSequence
import LeanC.Contract.Activation
import LeanC.HeapSource
import LeanC.Contract.Refinement

/-! The source operations shared by a registered writer and its call sites. -/
namespace LeanC.Native.Heap.WriteThrough
open LeanC.Clight
variable {scope : List Type}

/-- The body uses ordinary positional references in its own scope.
The same dereference occurs on both sides of the memory transition. -/
abbrev slots (d : ScalarDecl) := [CPointerType d.type,d.type]
abbrev params (d : ScalarDecl) := CVarScope.cons (CPointerType d.type) (.cons d.type .nil)
abbrev FunctionRef (scope : List Type) (d : ScalarDecl) :=
  CVarRef (ScopedDraft scope) (CFunctionType (params d) false d.type)

def location (d : ScalarDecl) : CExpr (ScopedDraft (slots d)) d.type :=
  .deref (.var ⟨0,rfl⟩)

def value (d : ScalarDecl) : CExpr (ScopedDraft (slots d)) d.type := .var ⟨1,rfl⟩

open IntegerModel Aggregate Contracts

/-- Only the second formal is an integer. -/
def input (k : IntKind) (z : Int) : IntegerBindings := fun i =>
  if i = 1 then some (k,z) else none

/-- Reuse the checked integer language for transformations before a store.
The original scalar argument also works at floating declarations. -/
inductive Rhs : ScalarDecl → Type 2 where
  | argument {d} : Rhs d
  | integer {k : IntKind}
      (term : IntegerTerm (ScopedDraft (slots (.integer (.fixed k)))) (.fixed k))
      (result : Int → Int)
      (defined : ∀ z, InRange k z → term.Evaluates (input k z) (result z)) :
      Rhs (.integer (.fixed k))

namespace Rhs
variable {d : ScalarDecl} (r : Rhs d)

def expr : {d : ScalarDecl} → Rhs d → CExpr (ScopedDraft (slots d)) d.type
  | d, .argument => value d
  | _, .integer t _ _ => t.expr

def output : {d : ScalarDecl} → Rhs d → Int → Int
  | _, .argument => id
  | _, .integer _ f _ => f

theorem range {z : Int} (ok : scalarRange d.kind z) : scalarRange d.kind (r.output z) := by
  cases r with
  | argument => exact ok
  | integer t f ev => exact (ev z ok).range

theorem operations :
    CExpr.SequenceProof (CExpr.constantLimits (slots d))
      (location d) (storeRhs r.expr) (location d) none := by
  refine (CExpr.fixedAssignment (fun _ => ⟨rfl,rfl⟩) ?_).seqConstant
    (CExpr.fixedResources fun _ => ⟨rfl,rfl⟩)
  intro n
  cases r with
  | argument => exact ⟨rfl,rfl⟩
  | integer t _ _ => exact ⟨(t.scalarCost n).1,(t.scalarCost n).2.1.trans (t.scalarCost 0).2.1.symm⟩

def time := (returnTime r.operations.time).val
def cells (n : Nat) := r.operations.cells.val n + (slots d).length
def charges : SourceCosts := SourceCosts.activation r.operations.charges (slots d).length

theorem activation (n : Nat) :
    CExpr.Usage.Fits (fun t m => ∃ a b,
      (((location d).assignment r.expr n).seq ((location d).usage n)) a b ∧
      t = a + 1 ∧ m = b + (slots d).length) (r.time n) (r.cells n) := by
  obtain ⟨⟨a,b,run⟩,fits⟩ := r.operations.bounds n
  refine ⟨⟨_,_,a,b,run,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,used,rfl,rfl⟩
  exact ⟨Nat.add_le_add_right (fits used).1 _,Nat.add_le_add_right (fits used).2 _⟩

variable {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) (cell : Fin count.toNat)

abbrev Event := (Nat × Nat) × Int
abbrev Spec := Contract Int Int Contents (Nat × Nat) Event
def writes (event : Event) (loc : Nat × Nat) := event.1 = loc

/-- The domain selects the uses advertised by this publication. Record
the store even when the destination already contains that value. -/
def runs (domain : Int → Prop) : Behavior Int Int Contents Event := fun a =>
  ValidContents h a.initial ∧ scalarRange d.kind a.input ∧ domain a.input ∧
  a.result = r.output a.input ∧ a.final = write a.initial ref cell a.result ∧
  a.history = ((ref.id,cell.val),a.result)

def spec (domain : Int → Prop) (value : Int → Int) : Spec where
  requires z w := ValidContents h w ∧ scalarRange d.kind z ∧ domain z
  ensures z w v after := v = value z ∧ after = write w ref cell v
  modifies _ _ loc := (ref.id,cell.val) = loc
  history a := a.history = ((ref.id,cell.val),a.result)
  time := r.time
  memory := r.cells

theorem realizes (domain : Int → Prop) :
    Holds (r.spec ref cell domain r.output) writes (r.runs ref cell domain) ⟨r.time⟩ ⟨r.cells⟩ := by
  refine ⟨?_,fun _ e => ⟨e.1,e.2.1,e.2.2.1⟩,fun _ e => ⟨e.2.2.2.1,e.2.2.2.2.1⟩,
    ?_,fun _ e => e.2.2.2.2.2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [spec]⟩
  · intro z w pre
    exact ⟨⟨z,w,r.output z,write w ref cell (r.output z),((ref.id,cell.val),r.output z)⟩,
      ⟨pre.1,pre.2.1,pre.2.2,rfl,rfl,rfl⟩,rfl,rfl⟩
  · intro a e loc wrote
    rw [e.2.2.2.2.2] at wrote
    exact wrote

/-- The client requires forwarding on its domain. An implementation may
compute a different value on inputs outside that domain. -/
def Meets (domain : Int → Prop) : Prop :=
  ∀ {h : CHeap scalarTarget} {count : Int} (ref : CDynamicMemoryBlock h ⟨d,count⟩)
    (cell : Fin count.toNat),
    (r.spec ref cell domain r.output).Refines (r.spec ref cell domain id) writes

theorem meetsOf {domain : Int → Prop}
    (same : ∀ z, scalarRange d.kind z → domain z → r.output z = z) : r.Meets domain := by
  intro h count ref cell
  refine Contract.Refines.of_permits (a := r.spec ref cell domain r.output) (b := r.spec ref cell domain id) (writes := writes) (fun _ _ pre => pre) ?_ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)
    (by simp [spec])
  intro a allowed
  exact ⟨allowed.1,⟨allowed.2.1.1.trans (same _ allowed.1.2.1 allowed.1.2.2),allowed.2.1.2⟩,
    allowed.2.2⟩

include ref cell in
theorem Meets.result {r : Rhs d} {domain : Int → Prop} (ok : r.Meets domain)
    {z : Int} (fits : scalarRange d.kind z) (pre : domain z) : r.output z = z := by
  have proof := (r.realizes ref cell domain).refine (ok ref cell)
  exact (proof.ensures ⟨z,fun _ _ => none,r.output z,write (fun _ _ => none) ref cell (r.output z),
    ((ref.id,cell.val),r.output z)⟩ ⟨ValidContents.empty h,fits,pre,rfl,rfl,rfl⟩).1

end Rhs

structure Selection (d : ScalarDecl) where
  body : Rhs d
  domain : Int → Prop
  verified : body.Meets domain

def direct (d : ScalarDecl) : Selection d :=
  ⟨.argument,fun _ => True,Rhs.meetsOf _ (fun _ _ _ => rfl)⟩

abbrev operations (d : ScalarDecl) := (direct d).body.operations
abbrev time (d : ScalarDecl) := (direct d).body.time
abbrev cells (d : ScalarDecl) := (direct d).body.cells
abbrev charges (d : ScalarDecl) : SourceCosts := (direct d).body.charges
abbrev activation (d : ScalarDecl) (n : Nat) := (direct d).body.activation n

variable {d : ScalarDecl}

/-- The same two typed argument positions apply when either operand
itself invokes the writer. -/
def operands (address : CExpr (ScopedDraft scope) (CPointerType d.type))
    (scalar : CExpr (ScopedDraft scope) d.type) (i : Fin (slots d).length) :
    @CExpr (ScopedDraft scope) _ ((slots d).get i) ((params d).witnessAt i) :=
  match i with
  | ⟨0,_⟩ => address
  | ⟨1,_⟩ => scalar

def invokeAt (fn : FunctionRef scope d) (address : CExpr (ScopedDraft scope) (CPointerType d.type))
    (scalar : CExpr (ScopedDraft scope) d.type) : CExpr (ScopedDraft scope) d.type :=
  .invoke fn (operands address scalar) (time d) (cells d)

def site (fn : FunctionRef scope d) : CallSite :=
  ⟨fn.toNat,CFunctionType (params d) false d.type,time d,cells d⟩

end LeanC.Native.Heap.WriteThrough
