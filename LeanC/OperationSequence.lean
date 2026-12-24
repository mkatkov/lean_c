import LeanC.Construction

/-- A parameter scope inherits every resource and obligation of the
calling context, including its source model for additional charges. -/
def LeanC.ScopedDraft.forParameters {scope : List Type} (ctx : LeanC.ScopedDraft scope)
    (ts : List Type) : LeanC.ScopedDraft ts :=
  ⟨ctx.pool,ctx.rs,ctx.store,ctx.requiresCost,ctx.requiresResources,ctx.coversCall⟩

namespace LeanC.CExpr

variable {scope slots : List Type} {α β : Type} [IsCType α] [IsCType β]
    {ctx : ScopedDraft scope} {a : CExpr (ScopedDraft scope) α} {b : CExpr (ScopedDraft slots) β}
    {left : Option (StoreRhs scope)} {right : Option (StoreRhs slots)}

/-- The second operation starts after the first. The standard memory
projection is reusable scratch space. Retained objects require storage
accounting in addition to this projection. -/
def sequenceCostIn (a : CExpr (ScopedDraft scope) α) (left : Option (StoreRhs scope))
    (b : CExpr (ScopedDraft slots) β) (right : Option (StoreRhs slots))
    {R : Type} [CResourceType R] [CResource R]
    (charge : {γ : Type} → [IsCType γ] → CExpr (ScopedDraft scope) γ → R)
    (next : {γ : Type} → [IsCType γ] → CExpr (ScopedDraft slots) γ → R) (store : R) : R :=
  CResource.seqCombine (a.operationCost left charge store) (b.operationCost right next store)

/-- In an unchanged scope both operations use the same local charge. -/
def sequenceCost (a : CExpr (ScopedDraft scope) α) (left : Option (StoreRhs scope))
    (b : CExpr (ScopedDraft scope) β) (right : Option (StoreRhs scope))
    {R : Type} [CResourceType R] [CResource R]
    (charge : {γ : Type} → [IsCType γ] → CExpr (ScopedDraft scope) γ → R) (store : R) : R :=
  sequenceCostIn a left b right charge charge store

/-- Two separate authorizations do not imply that the pair meets the
same requirement. Check the composed cost before lowering the pair. -/
structure SequenceProof (ctx : ScopedDraft scope)
    (a : CExpr (ScopedDraft scope) α) (left : Option (StoreRhs scope))
    (b : CExpr (ScopedDraft slots) β) (right : Option (StoreRhs slots)) : Prop where
  first : ResourceProof ctx a left
  second : ResourceProof (ctx.forParameters slots) b right
  accepted : ctx.requiresCost (sequenceCostIn a left b right work work ⟨fun _ => 1⟩)
    (sequenceCostIn a left b right scratch scratch CResource.zero)
  additional : ctx.requiresResources
    (SourceCosts.seq (a.operationCharges left) (b.operationCharges right))

/-- Read the derived bounds directly from a checked sequence. The source
terms, assignment operands and charges come from its indices. -/
def SequenceProof.time (_h : SequenceProof ctx a left b right) :=
  sequenceCostIn a left b right work work ⟨fun _ => 1⟩

def SequenceProof.cells (_h : SequenceProof ctx a left b right) :=
  sequenceCostIn a left b right scratch scratch CResource.zero

def SequenceProof.charges (_h : SequenceProof ctx a left b right) : SourceCosts :=
  SourceCosts.seq (a.operationCharges left) (b.operationCharges right)

theorem SequenceProof.admission (h : SequenceProof ctx a left b right) :
    ctx.requiresCost h.time h.cells ∧ ctx.requiresResources h.charges :=
  ⟨h.accepted,h.additional⟩

theorem ResourceProof.seq (p : ResourceProof ctx a left) (q : ResourceProof (ctx.forParameters slots) b right)
    (ok : ctx.requiresCost (sequenceCostIn a left b right work work ⟨fun _ => 1⟩)
      (sequenceCostIn a left b right scratch scratch CResource.zero) := by exact sourceCosts)
    (extra : ctx.requiresResources (SourceCosts.seq (a.operationCharges left) (b.operationCharges right))
      := by exact sourceCosts) :
    SequenceProof ctx a left b right := ⟨p,q,ok,extra⟩

theorem SequenceProof.bounds (h : SequenceProof ctx a left b right) (n : Nat) :
    ((a.operationUsage left n).seq (b.operationUsage right n)).Fits
      (h.time.val n) (h.cells.val n) :=
  (h.first.bounds n).seq (h.second.bounds n)

theorem SequenceProof.paths {R : Type} [CResourceType R] [CResource R]
    {prices : SourceCharges R} {law : SourceLaw R} {limit : R}
    (h : SequenceProof (ctx.limiting prices law limit) a left b right) :
    (CResource.seqCombine (operationPaths law prices a left)
      (operationPaths law prices b right)).Fits limit :=
  ((operationPaths_fits law prices).seq (operationPaths_fits law prices)).weaken h.additional.2

/-- A cap for the whole sequence pays for both operands, including
any right-hand sides. Keep every obligation of the original context. -/
theorem SequenceProof.fits_iff (h : SequenceProof ctx a left b right) (workLimit cellLimit : Nat) :
    SequenceProof (ctx.requiring (fun t m => ∀ n, t.val n ≤ workLimit ∧ m.val n ≤ cellLimit))
      a left b right ↔ ∀ n, h.time.val n ≤ workLimit ∧ h.cells.val n ≤ cellLimit := by
  constructor
  · exact fun use => use.accepted.2
  · intro fits
    refine ⟨.derive ⟨h.first.accepted,fun n => ?_⟩ h.first.additional,
      .derive ⟨h.second.accepted,fun n => ?_⟩ h.second.additional,⟨h.accepted,fits⟩,h.additional⟩
    · exact ⟨Nat.le_trans (Nat.le_add_right _ _) (fits n).1,
        Nat.le_trans (Nat.le_max_left _ _) (fits n).2⟩
    · exact ⟨Nat.le_trans (Nat.le_add_left _ _) (fits n).1,
        Nat.le_trans (Nat.le_max_right _ _) (fits n).2⟩

/-- An extra model need not order either operand below their composition.
The constructor checks the two operands and their combined charge. -/
theorem SequenceProof.limiting_iff (h : SequenceProof ctx a left b right)
    {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
    (law : SourceLaw R) (limit : R) :
    SequenceProof (ctx.limiting prices law limit) a left b right ↔
      law.covers (a.operationCharges left prices) limit ∧
      law.covers (b.operationCharges right prices) limit ∧ law.covers (h.charges prices) limit := by
  refine ⟨fun use => ⟨use.first.additional.2,use.second.additional.2,use.additional.2⟩,?_⟩
  rintro ⟨one,two,both⟩
  exact ⟨.derive h.first.accepted ⟨h.first.additional,one⟩,
    .derive h.second.accepted ⟨h.second.additional,two⟩,h.accepted,h.additional,both⟩

/-- A reload repeats the address computation from the original expression. -/
abbrev ResourceProof.ThenRead (_h : ResourceProof ctx a left) :=
  SequenceProof ctx a left a none

theorem SequenceProof.transfer {next : ScopedDraft scope}
    (h : SequenceProof ctx a left b right) (same : next.requiresCost = ctx.requiresCost)
    (ext : next.requiresResources = ctx.requiresResources := by rfl)
    (calls : next.coversCall = ctx.coversCall := by rfl) :
    SequenceProof next a left b right := by
  refine ⟨h.first.transfer same ext calls,h.second.transfer same ext calls,?_,ext.symm ▸ h.additional⟩
  rw [same]
  exact h.accepted

abbrev constantLimits (scope : List Type) :=
  ((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring (.memory MemoryComplexity_O1)

theorem ResourceProof.seqConstant (p : ResourceProof (constantLimits scope) a left)
    (q : ResourceProof (constantLimits slots) b right) :
    SequenceProof (constantLimits scope) a left b right := by
  refine ⟨p,q,⟨⟨True.intro,?_⟩,?_⟩,trivial⟩
  · obtain ⟨c,n,h⟩ := p.accepted.1.2
    obtain ⟨d,m,k⟩ := q.accepted.1.2
    refine ⟨c+d,max n m,fun x ok => ?_⟩
    rw [Nat.add_mul]
    exact Nat.add_le_add (h x (Nat.le_trans (Nat.le_max_left _ _) ok))
      (k x (Nat.le_trans (Nat.le_max_right _ _) ok))
  · exact BigO.max_bound p.accepted.2 q.accepted.2

end LeanC.CExpr

namespace LeanC
open CExpr

namespace CAssign
variable {scope : List Type}

def cost (op : CAssign scope) {R : Type} [CResourceType R] [CResource R]
    (charge : {α : Type} → [IsCType α] → CExpr (ScopedDraft scope) α → R) (store : R) :=
  letI := op.decl
  op.dest.operationCost (storeRhs op.rhs) charge store

def usage (op : CAssign scope) (n : Nat) :=
  letI := op.decl
  op.dest.assignment op.rhs n

theorem fits (op : CAssign scope) (n : Nat) : (op.usage n).Fits
    ((op.cost work ⟨fun _ => 1⟩).val n) ((op.cost scratch CResource.zero).val n) := by
  letI := op.decl
  exact op.dest.assignment_fits op.rhs n

end CAssign

namespace CReturn
variable {σ β : Type} {Step : (σ → σ) → Type u} {Read : (σ → β) → Type v}
    {update : σ → σ} {observe : σ → β} (body : CReturn Step Read update observe)
    {scope : List Type} {α : Type} [IsCType α]
    (write : ∀ {f}, Step f → CAssign scope)
    (read : ∀ {g}, Read g → CExpr (ScopedDraft scope) α)

/-- Use one traversal for both standard projections and any additional
source resource. A store and a return can have different charges. -/
def cost {R : Type} [CResourceType R] [CResource R]
    (charge : {δ : Type} → [IsCType δ] → CExpr (ScopedDraft scope) δ → R)
    (store ret : R) :=
  CResource.seqCombine (body.action.fold (fun op => (write op).cost charge store) CResource.seqCombine)
    (CResource.seqCombine ((read body.result).resource charge) ret)

def time := body.cost write read work ⟨fun _ => 1⟩ ⟨fun _ => 1⟩
def cells := body.cost write read scratch CResource.zero CResource.zero

def usage (n : Nat) :=
  (body.action.fold (fun op => (write op).usage n) Usage.seq).seq
    (((read body.result).usage n).seq .unit)

theorem bounds (n : Nat) :
    (body.usage write read n).Fits ((body.time write read).val n) ((body.cells write read).val n) := by
  obtain ⟨action,result⟩ := body
  apply Usage.Fits.seq
  · induction action with
    | one op => exact (write op).fits n
    | seq _ _ l r => exact l.seq r
  · exact ((read result).resource_fits n).seq (Usage.exact_fits 1 0)

end CReturn
end LeanC
