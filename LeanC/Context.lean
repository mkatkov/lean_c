import LeanC.TypeClasses
import LeanC.Complexity.Classes
import LeanC.Ops
import LeanC.Literals

namespace LeanC
universe u v

/-
WHAT a context is: the information carried along one program path —
which variables are in scope, which branch propositions hold, and which
resources have been assigned. WHY resources live here: sequencing and
branching must combine "what did each side cost" on exit. Keys are
types distinguished by `CResourceType` — no strings. See `RStore`.
-/

/-- Combining operations per resource type. Each resource says how it
composes; sequencing/branching/looping combine existing resources via
these instances (`seqCombine`/`branchCombine`). Just an instance per
resource type — no edits here for new resources. -/
class CResource (R : Type 0) [CResourceType R] where
  zero : R
  seqCombine : R → R → R
  branchCombine : R → R → R
  /-- A static bound for two possible charges. Models whose branch
  pays for a decision should override this operation. -/
  merge : R → R → R := branchCombine

/-- A numeric resource declares which growth axes describe its projection.
A dimensionless count can support several. These labels alone establish
no relation to a particular execution or machine. -/
class HasCost (R : Type 0) where
  cost : R → (Nat → Nat)
  supports : ResourceAxis → Bool

/-- A work bound as a function of input size. -/
structure StepCost where
  val : Nat → Nat

instance : CResourceType StepCost where
  isResourceType := True

instance : CResource StepCost where
  zero := ⟨fun _ => 0⟩
  seqCombine a b := ⟨fun n => a.val n + b.val n⟩
  branchCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n) + 1⟩
  merge a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩

instance : HasCost StepCost where
  supports axis := axis == .time
  cost := (·.val)

/-- Peak reusable cells as a function of input size.
Both sequencing and alternatives take the maximum. -/
structure CellCost where
  val : Nat → Nat

instance : CResourceType CellCost where
  isResourceType := True

instance : CResource CellCost where
  zero := ⟨fun _ => 0⟩
  seqCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩
  branchCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩

instance : HasCost CellCost where
  supports axis := axis == .memory
  cost := (·.val)

/-- A requirement on the two source bounds of the same computation.
A context can impose a growth class, a concrete limit, or both. -/
abbrev SourceRequirement := StepCost → CellCost → Prop

/-- Membership witness in `Type` (not `Prop`): `head` selects the newest
entry (shadowing), `tail` selects an older one. Lives in `Type` (not
`Prop` like `List.Mem`) precisely so `RStore.get` can eliminate it to
return data (`R : Type 0`) — `Prop` elimination into `Type` is
disallowed, and `Option` would force a `none` case that kills proofs.
The witness itself selects old vs new — no type disequality needed. -/
inductive ResMem : List (Type 0) → Type 0 → Type 1 where
| head {R : Type 0} {Rs : List (Type 0)} : ResMem (R :: Rs) R
| tail {R S : Type 0} {Rs : List (Type 0)} : ResMem Rs R → ResMem (S :: Rs) R

/-- Heterogeneous resource store indexed by the list of present resource
types. The type itself is the key. Lookup takes a `ResMem` witness
(never runtime type comparison). No strings, no `Option`, no axioms.
Discipline (only `CResourceType` types) is enforced by
`CContext.setResource`, which requires the marker — the store itself is
unconstrained to keep matching proof-free. -/
inductive RStore : List (Type 0) → Type 1 where
| nil : RStore []
| cons {R : Type 0} {Rs : List (Type 0)} (v : R)
    (s : RStore Rs) : RStore (R :: Rs)

/-- WHAT `get` does: return the stored value of type `R`, guided by the
witness `h : ResMem Rs R`. `head` returns the newest shadowing entry;
`tail` recurses. Returns the correct type `R` directly — no `Option`,
so callers with `h` prove properties about the value itself. -/
def RStore.get {Rs : List (Type 0)} (s : RStore Rs) {R : Type 0}
    (h : ResMem Rs R) : R :=
  match s, h with
  | .cons v _, .head => v
  | .cons _ tl, .tail h' => get tl h'

/-- WHAT a context provides: existence witness + typed retrieval +
assignment. `resourceExists R ctx` is `ResMem ctx.rs R` for `DraftCtx`
(inhabited = present, in `Type` so it can drive `get`); `getResource`
needs its witness `h` and returns the correct type `R` (no `Option`);
`setResource` conses (old entries shadowed, still reachable via `tail`
witnesses). -/
class CContext (Γ : Type v) where
  /-- Declared object types in positional (de Bruijn) order. -/
  bindings : List Type := []
  isCContext : Prop
  resourceExists : {R : Type 0} → [CResourceType R] → Γ → Type 1
  getResource : {R : Type 0} → [CResourceType R] → (ctx : Γ) →
    (h : resourceExists (R := R) ctx) → R
  setResource : {R : Type 0} → [CResourceType R] → Γ → R → Γ

/-- WHAT a pool entry is: one live global-static object — its C type plus
`cells` (static footprint in `size_of` units). Pool is data, not a
bound; costs (if any) are assigned per resource type via `setResource`. -/
structure LiteralPoolEntry where
  (ty : Type)
  [h : IsCType ty]
  (cells : Nat)

/-- Program traversal keeps the declaration index and both obligations. -/
structure CallSite where
  (slot : Nat)
  (signature : Type)
  (declaredTime : Nat → Nat)
  (declaredMem : Nat → Nat)

/-- Local prices for the existing source operations. Operands are charged
by CExpr.resource. A call pays the callee contract and dispatch separately.
The scope distinguishes the same slot number in different declarations. -/
structure SourceCharges (R : Type) where
  literal : {α : Type} → [IsCType α] → CLiteral α → R
  variableAt : List Type → Nat → R
  address : List Type → Nat → R
  unary : UnaryOperation → Type → Type → R
  binary : BinaryOperation → Type → Type → Type → R
  conversion : {α β : Type} → ValidCast α β → R
  pointerAdd : Type → Type → R
  load : Type → R
  index : Type → Nat → Option Nat → R
  field : Type → Nat → Type → R
  invoke : List Type → CallSite → R
  dispatch : R
  store : Type → R
  returning : Nat → R
  /-- Convert and scale the count, then reserve storage. The price must
  cover every grant up to the supplied element capacity at each size. -/
  reserve : (element : Type) → (capacity : Nat → Nat) → R
  /-- Compute the common extent and copy the prefix. This prices any
  length up to the byte bound, without assuming monotone prices. -/
  copyPrefix : (previous element : Type) → (bytes : Nat → Nat) → R
  /-- Release a live object, including any required pointer conversion.
  A release may see any valid extent for this element declaration. -/
  release : (element : Type) → R

/-- A resource author proves these laws once. A smaller path charge is
covered by a larger bound. A skipped operand costs zero and the selected
branch pays for its decision through the model's choice rule. -/
structure SourceLaw (R : Type) [CResourceType R] [CResource R] where
  covers : R → R → Prop
  selected : R → R
  /-- Publishing alternatives incurs no additional run-time decision.
  Only coverage is required. The bound need not be least. -/
  merge : ∀ a b, covers a (CResource.merge a b) ∧ covers b (CResource.merge a b)
  refl : ∀ a, covers a a
  trans : ∀ {a b c}, covers a b → covers b c → covers a c
  empty : ∀ a, covers CResource.zero a
  seq : ∀ {a b c d}, covers a b → covers c d →
    covers (CResource.seqCombine a c) (CResource.seqCombine b d)
  yes : ∀ {a b} c, covers a b → covers (selected a) (CResource.branchCombine b c)
  no : ∀ {a c} b, covers a c → covers (selected a) (CResource.branchCombine b c)

/-- One computation can be priced under each model requested by its
context. This value contains no target code or target cost estimates. -/
abbrev SourceCosts := {R : Type} → [CResourceType R] → [CResource R] → SourceCharges R → R

/-- The scope is part of the context type. Updating the pool or resources
preserves all variable references in that scope. -/
structure ScopedDraft (bindings : List Type) where
  pool : List LiteralPoolEntry
  rs : List Type
  store : RStore rs
  requiresCost : SourceRequirement := fun _ _ => True
  requiresResources : SourceCosts → Prop := fun _ => True
  coversCall : List Type → CallSite → SourceCosts → Prop := fun _ _ _ => True

/-- Adding an obligation preserves those already requested. -/
@[instance_reducible] def ScopedDraft.requiring {scope} (ctx : ScopedDraft scope) (need : SourceRequirement) :
    ScopedDraft scope :=
  { ctx with requiresCost := fun t m => ctx.requiresCost t m ∧ need t m }

/-- Add a source limit without changing slots or target history estimates.
Every earlier requirement still applies to the very same operation. -/
@[instance_reducible] def ScopedDraft.limiting {scope} (ctx : ScopedDraft scope)
    {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
    (law : SourceLaw R) (limit : R) : ScopedDraft scope :=
  {ctx with
    requiresResources := fun costs =>
      ctx.requiresResources costs ∧ law.covers (costs prices) limit
    coversCall := fun slots site body =>
      ctx.coversCall slots site body ∧ law.covers (body prices) (prices.invoke slots site)}

abbrev DraftCtx := ScopedDraft []

def ScopedDraft.scope {bindings} (_ : ScopedDraft bindings) := bindings

/-- Instance search sees the empty resource list beneath subsequent updates. -/
@[instance_reducible] def ScopedDraft.empty (bindings : List Type) : ScopedDraft bindings := { pool := [], rs := [], store := .nil }

@[instance_reducible] def emptyDraft : DraftCtx := ScopedDraft.empty []

instance {bindings : List Type} : CContext (ScopedDraft bindings) where
  bindings := bindings
  isCContext := True
  resourceExists := (fun {R} [_] ctx => ResMem ctx.rs R)
  getResource := (fun {_R} [_] ctx h => ctx.store.get h)
  setResource := (fun {R} [_] ctx v =>
    { ctx with rs := R :: ctx.rs, store := .cons v ctx.store })

def extendWithLit {bindings} (ctx : ScopedDraft bindings) (e : LiteralPoolEntry) :
    ScopedDraft bindings := { ctx with pool := e :: ctx.pool }

/-- Set-then-get with the head witness returns what was set (by `rfl`). -/
theorem draft_get_set_same (ctx : DraftCtx) (R : Type 0) [CResourceType R]
    (v : R) :
    CContext.getResource (CContext.setResource ctx v) (ResMem.head) = v := rfl

/-- Setting `R1` preserves lookup of `R2` via an old `tail` witness (by
`rfl`). No type disequality needed — the witness selects old vs new. -/
theorem draft_get_set_other {R1 R2 : Type 0} [CResourceType R1]
    [CResourceType R2] (ctx : DraftCtx) (v : R1) (h : ResMem ctx.rs R2) :
    CContext.getResource (CContext.setResource ctx v) (ResMem.tail h) =
      CContext.getResource ctx h := rfl

/-- Freshly set resources exist (head witness, as data). -/
def draft_set_exists (ctx : DraftCtx) (R : Type 0) [CResourceType R]
    (v : R) :
    CContext.resourceExists (R := R) (CContext.setResource (R := R) ctx v) :=
  ResMem.head

end LeanC
