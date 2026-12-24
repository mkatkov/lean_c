import LeanC.Contract.SearchObservation
import LeanC.Contract.WriteThrough

/-! Consume the result of an address-returning traversal in the scope
of its caller. The traversal and the consumer share one generation.
The source relation records probe visits and consumer reads separately. -/
namespace LeanC.LocalBinding
open Contracts Clight Clight.IntegerModel Native.Heap LibcScan BoundedScan

/-- Operations whose definedness is established from a nullable byte
address. Each operation determines its own expression and observations. -/
inductive PointerUse where
  | isNull
  | readByte

namespace PointerUse
variable {slots : List Type} (u : PointerUse)
    (p : CVarRef (ScopedDraft slots) Traversal.VoidPtr)
    {n : Nat} {h : CHeap scalarTarget} {count : Int} {w : Contents}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {start : Nat} {xs : Bytes n}

def expr : CExpr (ScopedDraft slots) CInt32Type :=
  match u with
  | .isNull => .unop CNotOp.not (.var p)
  | .readByte => GuardedRead.expr p

def value (xs : Bytes n) (needle : Int) : Int :=
  match u with
  | .isNull => truthInt (memchr xs needle).isNone
  | .readByte => GuardedRead.value xs needle

def reads (atByte : Option Nat) : List Nat :=
  match u with
  | .isNull => []
  | .readByte => atByte.toList

def Eval (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (loc : Option Nat) (z : Int) (reads : List Nat) : Prop :=
  match u with
  | .isNull => z = truthInt loc.isNone ∧ reads = []
  | .readByte => GuardedRead.Eval w ref p (GuardedRead.expr p) loc z reads

theorem eval_iff (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    {needle : Int} {r : Option (Fin n × Unit)} (first : First (matchByte xs needle) 0 r)
    {z reads} :
    u.Eval p w ref (GuardedRead.address start (r.map Prod.fst)) z reads ↔
      z = u.value xs needle ∧ reads = u.reads (GuardedRead.address start (memchr xs needle)) := by
  have eq : r.map Prod.fst = memchr xs needle := congrArg (Option.map Prod.fst) first.eq_scan
  cases u with
  | readByte => exact GuardedRead.eval_iff ok a eq
  | isNull => simp [Eval,eq,GuardedRead.address,value,PointerUse.reads]

end PointerUse

structure Pointer where
  globals : List Type
  ref : CVarRef (ScopedDraft globals) (CFunctionType Traversal.search.params false Traversal.VoidPtr)
  limits : Nat → ScopedDraft Traversal.search.scope
  ready : Traversal.search.Ready limits
  use : PointerUse
  writers : Nat → WriteThrough.Selection LibcBuffer.byte := fun _ => WriteThrough.direct _

namespace Pointer
variable (b : Pointer)
abbrev scope := Scope b.globals Traversal.search.formals
abbrev saved := fresh b.scope Traversal.VoidPtr

def site : CallSite :=
  ⟨b.ref.toNat,Traversal.search.signature,Traversal.search.work.val,Traversal.search.cells.val⟩

def invoke : CExpr (ScopedDraft b.scope) Traversal.VoidPtr :=
  .invoke (global b.ref Traversal.search.formals) (argument b.globals Traversal.search.params)
    b.site.declaredTime b.site.declaredMem

def body := bind b.globals Traversal.search.params b.invoke b.use.expr

variable {n : Nat} {h : CHeap scalarTarget} {count needle : Int} {w : Contents}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {start : Nat} {xs : Bytes n}

def runs (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) (needle : Int) : Behavior Unit Int Int (List Nat × List Nat) := fun r =>
  r.initial = needle ∧ ∃ result,
    traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
      ⟨(),r.initial,result,r.final,r.history.1⟩ ∧
    b.use.Eval b.saved w ref (GuardedRead.address start (result.map Prod.fst)) r.result r.history.2

def spec (start : Nat) (xs : Bytes n) (needle : Int) : Contract Unit Int Int Empty (List Nat × List Nat) where
  requires _ c := c = needle
  ensures _ c z t := z = b.use.value xs c ∧ t = c
  modifies _ _ _ := False
  history r := r.history.1.length ≤ n ∧
    r.history.2 = b.use.reads (GuardedRead.address start (memchr xs r.initial))
  time := b.body.work.val
  memory := b.body.cells.val

/-- The forwarded length is the slice length. Its third parameter
is representable by the slice bound. Each activation has its own quote. -/
structure Prepared (b : Pointer) (ctx : Nat → ScopedDraft b.scope) : Prop where
  paid : ∀ n, b.body.Paid (ctx n)
  covered : ∀ n, (ctx n).coversCall b.scope b.site (Traversal.search.price n)

theorem source {ctx : Nat → ScopedDraft b.scope} (ready : b.Prepared ctx)
    (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (arg : InRange .s32 needle) :
    CContext.Satisfies (ctx n) (b.spec start xs needle) (fun _ _ => False)
      (b.runs w ref start xs needle) b.body.work b.body.cells b.body.charges := by
  have checked := LibcLoop.checked ref xs a.1 (b.ready n)
  obtain ⟨paid,extra⟩ := b.body.accepted (ready.paid n)
  refine ⟨⟨?_,fun _ r => r.1,?_,fun _ _ _ h => h.elim,?_,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [spec]⟩,paid,extra⟩
  · rintro ⟨⟩ c same
    change c = needle at same
    subst c
    obtain ⟨⟨_,s,r,t,tr⟩,run,_,eq⟩ :=
      checked.covers () needle ⟨arg,a.length,a.range ok⟩
    change s = needle at eq
    subst s
    exact ⟨⟨(),needle,_,t,tr,_⟩,⟨rfl,r,run,
      (b.use.eval_iff b.saved ok a (checked.ensures _ run).1).mpr ⟨rfl,rfl⟩⟩,rfl,rfl⟩
  · rintro ⟨_,c,z,s,tr⟩ ⟨_,r,run,ev⟩
    have post := checked.ensures _ run
    exact ⟨((b.use.eval_iff b.saved ok a post.1).mp ev).1,post.2⟩
  · rintro ⟨_,c,z,s,tr⟩ ⟨_,r,run,ev⟩
    exact ⟨(checked.history _ run).2,
      ((b.use.eval_iff b.saved ok a (checked.ensures _ run).1).mp ev).2⟩

end Pointer
end LeanC.LocalBinding
