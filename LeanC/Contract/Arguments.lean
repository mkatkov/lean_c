import LeanC.Contract.SizedCall

/-! Source binding for calls whose actual operands are saved variables.
Every occurrence selects its own slot from the typed invocation. The
caller supplies one frame for all positions, including repeated slots. -/
namespace LeanC.Contracts.Arguments
open Clight Clight.IntegerModel Native Native.Heap

/-- Pointer bindings retain the allocation generation and starting element.
An arbitrary binding grants no permission to read a byte. -/
structure Frame where
  pointers : Nat → Option (Nat × Nat)
  integers : IntegerBindings
  separate : ∀ i, pointers i = none ∨ integers i = none

def variableSlot {scope : List Type} {α : Type} [IsCType α] :
    CExpr (ScopedDraft scope) α → Option Nat
  | .var v => some v.toNat
  | _ => none

def variables {ts scope : List Type} (ps : CVarScope ts)
    (args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i)) :=
  List.ofFn fun i => (ts.get i, @variableSlot scope _ (ps.witnessAt i) (args i))

variable {scope : List Type} {α : Type} [IsCType α]
    {call : CExpr (ScopedDraft scope) α} {frame : Frame} {j : Nat}

def slots (call : CExpr (ScopedDraft scope) α) : List (Type × Option Nat) :=
  match call with
  | @CExpr.invoke _ _ _ _ _ ps _ args _ _ => variables ps args
  | _ => []

def slotAt (call : CExpr (ScopedDraft scope) α) (j : Nat) := (slots call)[j]?

/-- The typeclass witness is data in the heterogeneous argument list.
Retain it when recovering an integer term for the original count rule. -/
def integerTypeAt (call : CExpr (ScopedDraft scope) α) (j : Nat) (k : IntKind) : Prop :=
  match call with
  | @CExpr.invoke _ _ _ _ ts ps _ _ _ _ =>
    if h : j < ts.length then
      HEq (ps.witnessAt ⟨j,h⟩) (inferInstance : IsCType (IntegerDecl.fixed k).type)
    else False
  | _ => False

def IntegerAt (frame : Frame) (call : CExpr (ScopedDraft scope) α)
    (j : Nat) (k : IntKind) (z : Int) : Prop :=
  ∃ slot, slotAt call j = some ((IntegerDecl.fixed k).type,some slot) ∧
    frame.integers slot = some (k,z) ∧ InRange k z ∧ integerTypeAt call j k

variable {h : CHeap scalarTarget} {len len' : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len⟩}
    {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len'⟩}
    {start off n : Nat} {c : Int}

/-- A saved void pointer selects a live byte allocation and may
be one past its end. Check the qualification of the actual operand.
The callee requires its own slice and access evidence. -/
def PointerAt (frame : Frame) (call : CExpr (ScopedDraft scope) α) (j : Nat)
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len⟩) (start : Nat)
    (writable : Bool := false) : Prop :=
  ∃ slot, slotAt call j = some
    ((if writable then Traversal.VoidPtr else Traversal.ConstVoidPtr),some slot) ∧
    frame.pointers slot = some (ref.id,start) ∧ start ≤ len.toNat

def Search (frame : Frame) (call : CExpr (ScopedDraft scope) α)
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len⟩)
    (start : Nat) (needle : Int) (n : Nat) : Prop :=
  PointerAt frame call 0 ref start ∧ IntegerAt frame call 1 .s32 needle ∧
    IntegerAt frame call 2 .u64 n ∧ (slots call).length = 3

def Compare (frame : Frame) (call : CExpr (ScopedDraft scope) α)
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len⟩) (start : Nat)
    (other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len'⟩) (off n : Nat) : Prop :=
  PointerAt frame call 0 ref start ∧ PointerAt frame call 1 other off ∧
    IntegerAt frame call 2 .u64 n ∧ (slots call).length = 3

/-- Repeated occurrences of a saved variable agree, even across invocations
with different return types. No separation hypothesis is needed. -/
theorem PointerAt.agree {writable : Bool} {β : Type} [IsCType β]
    {second : CExpr (ScopedDraft scope) β} {i : Nat}
    (a : PointerAt frame call j ref start writable) (b : PointerAt frame second i other off writable)
    (same : slotAt call j = slotAt second i) : ref.id = other.id ∧ start = off := by
  obtain ⟨x,ax,px,_⟩ := a
  obtain ⟨y,ay,py,_⟩ := b
  obtain rfl : x = y := Option.some.inj (congrArg Prod.snd (Option.some.inj ((ax.symm.trans same).trans ay)))
  exact Prod.mk.inj (Option.some.inj (px.symm.trans py))

theorem PointerAt.unique {writable : Bool} (a : PointerAt frame call j ref start writable)
    (b : PointerAt frame call j other off writable) : ref.id = other.id ∧ start = off :=
  a.agree b rfl

theorem PointerAt.slice_unique {writable : Bool} {w : Contents} {xs ys : LibcScan.Bytes n}
    (a : PointerAt frame call j ref start writable) (b : PointerAt frame call j other off writable)
    (sx : LibcDifference.Slice w ref start xs) (sy : LibcDifference.Slice w other off ys) :
    xs = ys := by
  obtain ⟨same,pos⟩ := a.unique b
  funext i
  have byte := sx.2 i
  rw [same,pos] at byte
  exact Option.some.inj (byte.symm.trans (sy.2 i))

theorem IntegerAt.unique {k : IntKind} {x y : Int} (a : IntegerAt frame call j k x)
    (b : IntegerAt frame call j k y) : x = y := by
  obtain ⟨s,ax,px,_⟩ := a
  obtain ⟨t,ay,py,_⟩ := b
  obtain rfl : s = t := Option.some.inj (congrArg Prod.snd (Option.some.inj (ax.symm.trans ay)))
  exact congrArg Prod.snd (Option.some.inj (px.symm.trans py))

theorem Search.unique {d : Int} {m : Nat}
    (a : Search frame call ref start c n) (b : Search frame call other off d m) :
    ref.id = other.id ∧ start = off ∧ c = d ∧ n = m := by
  obtain ⟨same,pos⟩ := a.1.unique b.1
  exact ⟨same,pos,a.2.1.unique b.2.1,Int.ofNat_inj.mp (a.2.2.1.unique b.2.2.1)⟩

theorem Compare.unique {len₁ len₂ : Int}
    {left : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len₁⟩}
    {right : CDynamicMemoryBlock h ⟨LibcBuffer.byte,len₂⟩}
    {i k m : Nat} (a : Compare frame call ref start other off n)
    (b : Compare frame call left i right k m) :
    ref.id = left.id ∧ start = i ∧ other.id = right.id ∧ off = k ∧ n = m := by
  obtain ⟨same₁,pos₁⟩ := a.1.unique b.1
  obtain ⟨same₂,pos₂⟩ := a.2.1.unique b.2.1
  exact ⟨same₁,pos₁,same₂,pos₂,Int.ofNat_inj.mp (a.2.2.1.unique b.2.2.1)⟩

theorem Search.needle (bind : Search frame call ref start c n) :
    InRange .s32 c := by
  obtain ⟨_,_,_,range,_⟩ := bind.2.1
  exact range

private theorem variableSlot_declared {e : CExpr (ScopedDraft scope) α} {k : Nat}
    (slot : variableSlot e = some k) : scope[k]? = some α := by
  cases e <;> simp only [variableSlot,Option.some.injEq] at slot <;> try contradiction
  case var v => subst k; exact v.declared

theorem slotAt_declared {ty : Type} {k : Nat}
    (eq : slotAt call j = some (ty,some k)) : scope[k]? = some ty := by
  cases call <;> simp only [slotAt,slots,variables,List.getElem?_ofFn,List.getElem?_nil] at eq <;>
    try contradiction
  split at eq
  · obtain ⟨rfl,slot⟩ := Prod.mk.inj (Option.some.inj eq)
    rename_i ts ps args dt dm callee h
    letI := ps.witnessAt ⟨j,h⟩
    exact variableSlot_declared slot
  · contradiction

private theorem count_term {inst : IsCType α} (e : @CExpr (ScopedDraft scope) _ α inst)
    {slot : Nat} (ty : α = (IntegerDecl.fixed .u64).type)
    (same : HEq inst (inferInstance : IsCType (IntegerDecl.fixed .u64).type))
    (here : @variableSlot scope α inst e = some slot)
    (val : frame.integers slot = some (IntKind.u64,(n : Int))) (range : InRange .u64 n) :
    ∃ term : IntegerTerm (ScopedDraft scope) (.fixed .u64),
      HEq e term.expr ∧ term.Evaluates frame.integers n := by
  subst α
  have equal := eq_of_heq same
  subst inst
  cases e <;> simp only [variableSlot,Option.some.injEq] at here <;> try contradiction
  case var v =>
    subst slot
    exact ⟨.temp v,HEq.rfl,.temp _ val range⟩

theorem IntegerAt.count (bind : IntegerAt frame call j .u64 n) :
    ∃ term, SizedCall.argument call j term frame.integers n := by
  obtain ⟨slot,actual,val,range,same⟩ := bind
  cases call <;> simp only [slotAt,slots,variables,List.getElem?_ofFn,List.getElem?_nil] at actual <;>
    try contradiction
  split at actual
  · rename_i h
    obtain ⟨ty,here⟩ := Prod.mk.inj (Option.some.inj actual)
    simp only [integerTypeAt,SizedCall.argument,SizedCall.integerArgument,dite_eq_left h,SizedCall.TermAt] at same ⊢
    rename_i ts ps args dt dm callee
    letI := ps.witnessAt ⟨j,h⟩
    exact count_term (args ⟨j,h⟩) ty same here val range
  · contradiction

theorem Search.count (bind : Search frame call ref start c n) :
    ∃ term, SizedCall.argument call 2 term frame.integers n :=
  IntegerAt.count bind.2.2.1

theorem Compare.count (bind : Compare frame call ref start other off n) :
    ∃ term, SizedCall.argument call 2 term frame.integers n :=
  IntegerAt.count bind.2.2.1

/-- The count at this position of the typed invocation selects the
published charge covered by the caller, independent of the return type. -/
structure CountedAt (ctx : ScopedDraft scope) (f : Frame) (call : CExpr (ScopedDraft scope) α)
    (position : Nat) (site : CallSite) (provider : Nat → SourceCosts) (len : Nat) : Prop where
  single : exprCalls call = [site]
  count : ∃ term, SizedCall.argument call position term f.integers len
  paid : CExpr.ResourceProof ctx call
  covered : ctx.coversCall scope site (provider len)

end LeanC.Contracts.Arguments
