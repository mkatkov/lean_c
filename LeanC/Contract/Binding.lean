import LeanC.OperationSequence
import LeanC.Contract.Activation

/-! Source accounting for a producer and a consumer. Both pieces must
meet their own context, including requirements that are not monotone.
The enclosing rule supplies the live frame and the meaning of the slot. -/
namespace LeanC.CExpr

variable {scope slots : List Type} {α β : Type} [IsCType α] [IsCType β]
    (first : CExpr (ScopedDraft scope) α) (second : CExpr (ScopedDraft slots) β)

def seqWork : StepCost := sequenceCostIn first none second none work work ⟨fun _ => 1⟩
def seqCells : CellCost := sequenceCostIn first none second none scratch scratch CResource.zero
def seqCharges : SourceCosts := SourceCosts.seq (first.operationCharges none) (second.operationCharges none)

theorem seqBounds (n : Nat) :
    ((first.usage n).seq (second.usage n)).Fits ((first.seqWork second).val n)
      ((first.seqCells second).val n) :=
  (first.resource_fits n).seq (second.resource_fits n)

end LeanC.CExpr

/-- Price a subcomputation in the original caller's size measure. -/
def LeanC.ScopedDraft.withSize {scope : List Type} (ctx : ScopedDraft scope)
    (size : Nat → Nat) : ScopedDraft scope :=
  {ctx with requiresCost := fun w m => ctx.requiresCost ⟨w.val ∘ size⟩ ⟨m.val ∘ size⟩}

namespace LeanC.LocalBinding
open LeanC

abbrev Scope (globals formals : List Type) := globals ++ formals

variable {gs ts : List Type} {α β : Type} [IsCType α] [IsCType β]

/-- A registry lookup retains its position when locals are appended. -/
def global {gs : List Type} {σ : Type} [IsPointedCType σ]
    (ref : CVarRef (ScopedDraft gs) σ) (ts : List Type) :
    CVarRef (ScopedDraft (gs ++ ts)) σ := by
  refine ⟨ref.toNat,?_⟩
  have found : gs[ref.toNat]? = some σ := ref.declared
  change (gs ++ ts)[ref.toNat]? = some σ
  rw [List.getElem?_append_left (List.getElem?_eq_some_iff.mp found).choose,found]

/-- Forward a formal at its declared position, after the globals. -/
def argument (globals : List Type) {ts : List Type} (ps : CVarScope ts) (i : Fin ts.length) :
    @CExpr (ScopedDraft (globals ++ ts)) _ (ts.get i) (ps.witnessAt i) := by
  letI := ps.witnessAt i
  refine .var ⟨globals.length + i.val,?_⟩
  change (globals ++ ts)[globals.length + i.val]? = some (ts.get i)
  rw [List.getElem?_append_right (Nat.le_add_right _ _), Nat.add_sub_cancel_left,
    List.getElem?_eq_getElem i.isLt]
  rfl

/-- Append the slot so that positions in both parts of the old scope survive. -/
def fresh (scope : List Type) (α : Type) [IsCType α] :
    CVarRef (ScopedDraft (scope ++ [α])) α := by
  refine ⟨scope.length,?_⟩
  change (scope ++ [α])[scope.length]? = some α
  simp

theorem distinct {scope : List Type} (v : CVarRef (ScopedDraft scope) β) :
    v.toNat < (fresh scope α).toNat :=
  (List.getElem?_eq_some_iff.mp (show scope[v.toNat]? = some β from v.declared)).choose

/-- Each saved value extends the next expression's scope. The size map
selects the cost of this occurrence. Its correctness is an obligation
of the source derivation admitting the invocation. -/
inductive Locals : List Type → List Type → Type 1 where
  | done {scope} : Locals scope scope
  | save {scope slots : List Type} {γ : Type} [IsCType γ]
      (value : CExpr (ScopedDraft scope) γ) (size : Nat → Nat)
      (next : Locals (scope ++ [γ]) slots) : Locals scope slots

namespace Locals
variable {scope slots : List Type}

/-- Interpret exactly the same ordered expressions for usage, prices
and inventories. The last expression supplies the final operand. -/
def fold {A : Type u}
    (leaf : ∀ {s γ} [IsCType γ], CExpr (ScopedDraft s) γ → (Nat → Nat) → A)
    (join : A → A → A) (last : A) : {scope slots : List Type} → Locals scope slots → A
  | _, _, .done => last
  | _, _, @Locals.save _ _ γ inst e size next => join (@leaf _ γ inst e size) (next.fold (@leaf) join last)

def count (p : Locals scope slots) := p.fold (fun _ _ => 1) Nat.add 0

def work (p : Locals scope slots) (last : StepCost) :=
  p.fold (fun e size => StepCost.mk ((e.resource CExpr.work).val ∘ size)) CResource.seqCombine last

def cells (p : Locals scope slots) (last : CellCost) :=
  p.fold (fun e size => CellCost.mk ((e.resource CExpr.scratch).val ∘ size)) CResource.seqCombine last

def paths (p : Locals scope slots) (n : Nat) (last : CExpr.Usage) :=
  p.fold (fun e size => e.usage (size n)) CExpr.Usage.seq last

theorem fits (p : Locals scope slots) (n : Nat) {u : CExpr.Usage} {w : StepCost} {m : CellCost}
    (h : u.Fits (w.val n) (m.val n)) :
    (p.paths n u).Fits ((p.work w).val n) ((p.cells m).val n) := by
  induction p with
  | done => exact h
  | save e size next ih => exact (e.resource_fits (size n)).seq ih

def bill (p : Locals scope slots) (z : CExpr (ScopedDraft slots) β) : SourceCosts :=
  fun prices => p.fold (fun e _ => e.operationCharges none prices)
    CResource.seqCombine (z.operationCharges none prices)

/-- Check each further operand and each suffix. The context sees the
same size substitution in a local bound as in the enclosing sequence.
Requirements can be nonmonotone, so a whole-block check alone fails
to justify dropping these premises. -/
def Admitted {base : List Type} (ctx : ScopedDraft base)
    {slots β} [IsCType β] (last : CExpr (ScopedDraft slots) β) :
    {scope : List Type} → Locals scope slots → Prop
  | _, .done => CExpr.ResourceProof (ctx.forParameters slots) last
  | _, @Locals.save s _ _ _ e size rest =>
      CExpr.ResourceProof ((ctx.forParameters s).withSize size) e ∧
      rest.Admitted ctx last ∧
      ctx.requiresCost ((Locals.save e size rest).work (last.resource CExpr.work))
        ((Locals.save e size rest).cells (last.resource CExpr.scratch)) ∧
      ctx.requiresResources ((Locals.save e size rest).bill last)

end Locals

/-- A body starts with one producer, binds any further producers in order,
then evaluates the final expression in the resulting scope. -/
structure Body (gs ts : List Type) (α β : Type) [IsCType α] [IsCType β] where
  params : CVarScope ts
  first : CExpr (ScopedDraft (Scope gs ts)) α
  {slots : List Type}
  more : Locals (Scope gs ts ++ [α]) slots
  second : CExpr (ScopedDraft slots) β

def bind (globals : List Type) (params : CVarScope ts)
    (call : CExpr (ScopedDraft (Scope globals ts)) α)
    (use : CVarRef (ScopedDraft (Scope globals ts ++ [α])) α →
      CExpr (ScopedDraft (Scope globals ts ++ [α])) β) : Body globals ts α β :=
  ⟨params,call,.done,use (fresh _ α)⟩

namespace Body
variable (b : Body gs ts α β)

def saved := 1 + b.more.count

def blockWork := CResource.seqCombine (b.first.resource CExpr.work)
  (b.more.work (b.second.resource CExpr.work))
def blockCells := CResource.seqCombine (b.first.resource CExpr.scratch)
  (b.more.cells (b.second.resource CExpr.scratch))
def work := returnTime b.blockWork
def cells : CellCost := ⟨fun n => b.blockCells.val n + b.saved + ts.length⟩

def chargesAt {R : Type} [CResourceType R] [CResource R]
    (models : Nat → SourceCharges R) (n : Nat) :=
  CResource.seqCombine (CResource.seqCombine (b.first.operationCharges none (models n))
    (b.more.fold (fun e size => e.operationCharges none (models (size n)))
      CResource.seqCombine (b.second.operationCharges none (models n))))
    ((models n).returning ts.length)

def blockCharges : SourceCosts :=
  SourceCosts.seq (b.first.operationCharges none) (b.more.bill b.second)

/-- Unpriced syntax, as used when the context supplies all prices. -/
def charges : SourceCosts := SourceCosts.activation b.blockCharges ts.length

/-- Each occurrence selects both a provider and an argument size. -/
def usingProviders (activation : Nat → Nat → SourceCosts) (n : Nat) : SourceCosts :=
  fun model => b.chargesAt (fun k => {model with invoke := fun _ site => activation site.slot k model}) n

/-- Substitute the actual activation at each occurrence's own size. -/
def usingProvider (activation : Nat → SourceCosts) (n : Nat) : SourceCosts :=
  b.usingProviders (fun _ => activation) n

def paths (n : Nat) :=
  (b.first.usage n).seq (b.more.paths n (b.second.usage n))

theorem fits (n : Nat) : (b.paths n).Fits (b.blockWork.val n) (b.blockCells.val n) :=
  (b.first.resource_fits n).seq (b.more.fits n (w := b.second.resource CExpr.work)
    (m := b.second.resource CExpr.scratch) (b.second.resource_fits n))

def context (ctx : ScopedDraft (Scope gs ts)) := (ctx.forActivation ts.length).keeping b.saved

/-- The whole activation and the component expressions must be admitted.
Each call also needs coverage at its actual size from the admitting rule. -/
structure Paid (b : Body gs ts α β) (ctx : ScopedDraft (Scope gs ts)) : Prop where
  first : CExpr.ResourceProof (b.context ctx) b.first
  second : b.more.Admitted (b.context ctx) b.second
  accepted : (b.context ctx).requiresCost b.blockWork b.blockCells
  additional : (b.context ctx).requiresResources b.blockCharges

theorem accepted {ctx} (ok : b.Paid ctx) :
    ctx.requiresCost b.work b.cells ∧ ctx.requiresResources b.charges :=
  ⟨ok.accepted.2.2,ok.additional.2⟩

theorem pair_iff {ctx : ScopedDraft (Scope gs ts)} {params : CVarScope ts}
    {a : CExpr (ScopedDraft (Scope gs ts)) α} {z : CExpr (ScopedDraft (Scope gs ts ++ [α])) β} :
    (Body.mk params a .done z).Paid ctx ↔
      CExpr.SequenceProof ((ctx.forActivation ts.length).keeping 1) a none z none :=
  ⟨fun h => ⟨h.first,h.second,h.accepted,h.additional⟩,
    fun h => ⟨h.first,h.second,h.accepted,h.additional⟩⟩

end Body
end LeanC.LocalBinding
