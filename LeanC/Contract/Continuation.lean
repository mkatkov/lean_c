import LeanC.Contract.LiveBinding

/-! A continuation can bind checked applications of different providers. The argument terms and size witness belong to each occurrence.
The first pointer stays in scope while later results are saved. -/
namespace LeanC.LocalBinding
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.LibcScan LeanC.Native.Heap
open LeanC.Contracts LeanC.BoundedScan

namespace Pointer
variable (b : Pointer) {scope slots : List Type}

/-- The two integer parameters are read by position. The pointer is
forwarded at its original type. No saved value can masquerade as a formal. -/
def inputs (n : Nat) (x : Int) : IntegerBindings := fun i =>
  if i = b.globals.length + 1 then some (.s32,x)
  else if i = b.globals.length + 2 then some (.u64,n) else none

structure Request (b : Pointer) (scope : List Type) where
  provider : CVarRef (ScopedDraft scope) (CFunctionType Traversal.search.params false Traversal.VoidPtr)
  slot : provider.toNat = b.ref.toNat
  buffer : CVarRef (ScopedDraft scope) Traversal.ConstVoidPtr
  base : buffer.toNat = b.globals.length
  key : IntegerTerm (ScopedDraft scope) (.fixed .s32)
  count : IntegerTerm (ScopedDraft scope) (.fixed .u64)
  needle : Nat → Int → Int
  size : Nat → Nat
  arguments : ∀ (n : Nat) (x : Int), InRange .u64 n → InRange .s32 x → InRange .u64 (size n) →
    key.Evaluates (b.inputs n x) (needle n x) ∧ count.Evaluates (b.inputs n x) (size n)

namespace Request
variable {b} (r : Request b scope)

def args (i : Fin Traversal.search.formals.length) :
    @CExpr (ScopedDraft scope) _ (Traversal.search.formals.get i) (Traversal.search.params.witnessAt i) :=
  match i with
  | ⟨0,_⟩ => (CExpr.var r.buffer : CExpr (ScopedDraft scope) Traversal.ConstVoidPtr)
  | ⟨1,_⟩ => r.key.expr
  | ⟨2,_⟩ => r.count.expr

def call : CExpr (ScopedDraft scope) Traversal.VoidPtr :=
  .invoke r.provider r.args b.site.declaredTime b.site.declaredMem

end Request

abbrev Ref (s : List Type) := CVarRef (ScopedDraft s) Traversal.VoidPtr

/-- The writer consumes a saved address and an evaluated byte expression.
A global reference identifies the provider independently of local slots. -/
structure Update (b : Pointer) (scope : List Type) where
  provider : WriteThrough.FunctionRef scope LibcBuffer.byte
  declared : provider.toNat < b.globals.length
  distinct : provider.toNat ≠ b.ref.toNat
  term : IntegerTerm (ScopedDraft scope) (.fixed .u8)
  value : Nat → Int → Int
  arguments : ∀ (n : Nat) (x : Int), InRange .u64 n → InRange .s32 x → term.Evaluates (b.inputs n x) (value n x)
  admitted : ∀ (n : Nat) (x : Int), InRange .u64 n → InRange .s32 x →
    (b.writers provider.toNat).domain (value n x)

def writerSite (b : Pointer) (slot : Nat) : CallSite :=
  let r := (b.writers slot).body
  ⟨slot,CFunctionType (WriteThrough.params LibcBuffer.byte) false CUInt8Type,r.time,r.cells⟩

def Update.call {b} (u : Update b scope) (target : Ref scope) :=
  let r := (b.writers u.provider.toNat).body
  CExpr.invoke u.provider
    (WriteThrough.operands (d := LibcBuffer.byte) (.cast (.var target) .fromVoid) u.term.expr) r.time r.cells

/-- The final expression can choose a consumer of the first pointer by
testing the latest pointer. The producer of either value runs only once. -/
def choose (first latest : Ref scope) (miss hit : PointerUse) : CExpr (ScopedDraft scope) CInt32Type :=
  .tern (PointerUse.isNull.expr latest) (miss.expr first) (hit.expr first)

/-- Source evidence indexed by the actual continuation. A save appends
one fresh slot. The terminal rule mentions the original slot and the
latest result, even if the first has been used many times. -/
inductive Continues (b : Pointer) : {scope slots : List Type} →
    Ref scope → Ref scope → Locals scope slots → CExpr (ScopedDraft slots) CInt32Type → Type 2 where
  | observe {s} (first latest : Ref s) (hit : PointerUse) :
      Continues b first latest .done (choose first latest b.use hit)
  | save {s t} {first latest : Ref s} {more : Locals (s ++ [Traversal.VoidPtr]) t}
      {last : CExpr (ScopedDraft t) CInt32Type} (r : Request b s)
      (next : Continues b (global first [Traversal.VoidPtr]) (fresh s Traversal.VoidPtr) more last) :
      Continues b first latest (.save r.call r.size more) last
  | store {s t} {first latest : Ref s} {more : Locals (s ++ [CUInt8Type]) t}
      {last : CExpr (ScopedDraft t) CInt32Type} (u : Update b s)
      (next : Continues b (global first [CUInt8Type]) (global latest [CUInt8Type]) more last) :
      Continues b first latest (.save (u.call latest) id more) last

variable {b} {first latest : Ref scope} {more : Locals scope slots}
    {last : CExpr (ScopedDraft slots) CInt32Type}

namespace Continues

/-- Model the read-only prefix of a live allocation at the current step. -/
def take (xs : Nat → Int) (n : Nat) : Bytes n := fun i => xs i.val

def index (xs : Nat → Int) (n : Nat) (x : Int) :=
  (memchr (take xs n) x).map Fin.val

/-- A write list is relative to the original slice, in evaluation order. -/
structure Outcome where
  use : PointerUse
  changes : List (Nat × Int)
  enabled : Prop

def replace (xs : Nat → Int) (i : Nat) (v : Int) : Nat → Int :=
  fun j => if j = i then v else xs j

def outcome (n : Nat) (x : Int) :
    {s t : List Type} → {a z : Ref s} → {p : Locals s t} →
    {e : CExpr (ScopedDraft t) CInt32Type} → Continues b a z p e →
      (Nat → Int) → Option Nat → Outcome
  | _,_,_,_,_,_, .observe _ _ hit, _, latest =>
    ⟨if latest.isNone then b.use else hit,[],True⟩
  | _,_,_,_,_,_, .save r next, xs, _ =>
    next.outcome n x xs (index xs (r.size n) (r.needle n x))
  | _,_,_,_,_,_, .store u next, xs, latest =>
    match latest with
    | none => ⟨b.use,[],False⟩
    | some i =>
      let rest := next.outcome n x (replace xs i (u.value n x)) (some i)
      ⟨rest.use,(i,u.value n x) :: rest.changes,rest.enabled⟩

/-- Charge coverage must hold at the actual extended scope and size. -/
def Covered (ctx : ScopedDraft b.scope) (n : Nat) :
    {scope slots : List Type} → {first latest : Ref scope} → {more : Locals scope slots} →
    {last : CExpr (ScopedDraft slots) CInt32Type} → Continues b first latest more last → Prop
  | _,_,_,_,_,_, .observe .. => True
  | s,_,_,_,_,_, .save r next =>
    ctx.coversCall s b.site (Traversal.search.price (r.size n)) ∧ next.Covered ctx n
  | s,_,_,_,_,_, .store u next =>
    ctx.coversCall s (b.writerSite u.provider.toNat) (b.writers u.provider.toNat).body.charges ∧
      next.Covered ctx n

/-- The enclosing slice must cover every computed length. -/
def extent (n : Nat) :
    {scope slots : List Type} → {first latest : Ref scope} → {more : Locals scope slots} →
    {last : CExpr (ScopedDraft slots) CInt32Type} → Continues b first latest more last → Nat
  | _,_,_,_,_,_, .observe .. => n
  | _,_,_,_,_,_, .save r next => max (r.size n) (next.extent n)
  | _,_,_,_,_,_, .store _ next => next.extent n

end Continues
export Continues (take)

def applyWrites (w : Contents) (id start : Nat) (changes : List (Nat × Int)) : Contents :=
  changes.foldl (fun before entry g j =>
    if g = id ∧ j = start + entry.1 then some entry.2 else before g j) w

def price (b : Pointer) (slot : Nat) : Nat → SourceCosts :=
  if slot = b.ref.toNat then Traversal.search.price else fun _ => (b.writers slot).body.charges

/-- Extend the original binding while retaining its first expression,
parameter scope and provider identity. -/
structure Block (b : Pointer) where
  {slots : List Type}
  more : Locals (b.scope ++ [Traversal.VoidPtr]) slots
  last : CExpr (ScopedDraft slots) CInt32Type
  checked : Continues b b.saved b.saved more last

/-- Infer the saved expressions and the final consumer from their derivation. -/
def finish {b : Pointer} {t : List Type}
    {more : Locals (b.scope ++ [Traversal.VoidPtr]) t}
    {last : CExpr (ScopedDraft t) CInt32Type}
    (checked : b.Continues b.saved b.saved more last) : b.Block :=
  ⟨more,last,checked⟩

namespace Block
variable (c : Block b)

def body : Body b.globals Traversal.search.formals Traversal.VoidPtr CInt32Type :=
  ⟨Traversal.search.params,b.invoke,c.more,c.last⟩

def outcome (xs : Nat → Int) (n : Nat) (x : Int) :=
  c.checked.outcome n x xs (Continues.index xs n x)

def final (w : Contents) (id start : Nat) (xs : Nat → Int) (n : Nat) (x : Int) :=
  applyWrites w id start (c.outcome xs n x).changes

/-- An intervening call may change the heap. Check the observation only
where it is needed, in the actual final contents of this invocation. -/
def Safe {h : CHeap scalarTarget} {count : Int} (w : Contents)
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat)
    (xs : Nat → Int) (n : Nat) (x : Int) :=
  (c.outcome xs n x).enabled ∧
    ((c.outcome xs n x).use = .readByte →
      LiveBinding.SameByte w (c.final w ref.id start xs n x) ref ref
        (GuardedRead.address start (memchr (take xs n) x)))

structure Prepared (c : Block b) (ctx : Nat → ScopedDraft b.scope) : Prop where
  domain : ∃ (h : CHeap scalarTarget) (w : Contents) (count : Int)
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start n : Nat)
    (xs : Nat → Int) (x : Int), ValidContents h w ∧ InRange .s32 x ∧
      LibcDifference.Slice w ref start (take xs (c.checked.extent n)) ∧ c.Safe w ref start xs n x
  paid : ∀ n, c.body.Paid (ctx n)
  covered : ∀ n, (ctx n).coversCall b.scope b.site (Traversal.search.price n) ∧
    c.checked.Covered (ctx n) n
  priced : ∀ n, (ctx n).requiresResources (c.body.usingProviders b.price n)

end Block
end Pointer
end LeanC.LocalBinding
