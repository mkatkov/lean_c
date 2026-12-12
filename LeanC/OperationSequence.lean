import LeanC.Construction

namespace LeanC.CExpr

variable {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    {ctx : ScopedDraft scope} {a : CExpr (ScopedDraft scope) α} {b : CExpr (ScopedDraft scope) β}
    {left right : Option (StoreRhs scope)}

/-- The second operation starts after the first. The standard memory
projection is reusable scratch space. Retained objects require storage
accounting in addition to this projection. -/
def sequenceCost (a : CExpr (ScopedDraft scope) α) (left : Option (StoreRhs scope))
    (b : CExpr (ScopedDraft scope) β) (right : Option (StoreRhs scope))
    {R : Type} [CResourceType R] [CResource R]
    (charge : {γ : Type} → [IsCType γ] → CExpr (ScopedDraft scope) γ → R) (store : R) : R :=
  CResource.seqCombine (a.operationCost left charge store) (b.operationCost right charge store)

/-- Two separate authorizations do not imply that the pair meets the
same requirement. Check the composed cost before lowering the pair. -/
structure SequenceProof (ctx : ScopedDraft scope)
    (a : CExpr (ScopedDraft scope) α) (left : Option (StoreRhs scope))
    (b : CExpr (ScopedDraft scope) β) (right : Option (StoreRhs scope)) : Prop where
  first : ResourceProof ctx a left
  second : ResourceProof ctx b right
  accepted : ctx.requiresCost (sequenceCost a left b right work ⟨fun _ => 1⟩)
    (sequenceCost a left b right scratch CResource.zero)

theorem ResourceProof.seq (p : ResourceProof ctx a left) (q : ResourceProof ctx b right)
    (ok : ctx.requiresCost (sequenceCost a left b right work ⟨fun _ => 1⟩)
      (sequenceCost a left b right scratch CResource.zero) := by exact sourceCosts) :
    SequenceProof ctx a left b right := ⟨p,q,ok⟩

theorem SequenceProof.bounds (h : SequenceProof ctx a left b right) (n : Nat) :
    ((a.operationUsage left n).seq (b.operationUsage right n)).Fits
      ((sequenceCost a left b right work ⟨fun _ => 1⟩).val n)
      ((sequenceCost a left b right scratch CResource.zero).val n) :=
  (h.first.bounds n).seq (h.second.bounds n)

/-- A reload repeats the address computation from the original expression. -/
abbrev ResourceProof.ThenRead (_h : ResourceProof ctx a left) :=
  SequenceProof ctx a left a none

theorem SequenceProof.transfer {next : ScopedDraft scope}
    (h : SequenceProof ctx a left b right) (same : next.requiresCost = ctx.requiresCost) :
    SequenceProof next a left b right := by
  refine ⟨h.first.transfer same,h.second.transfer same,?_⟩
  rw [same]
  exact h.accepted

abbrev constantLimits (scope : List Type) :=
  ((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring (.memory MemoryComplexity_O1)

theorem ResourceProof.seqConstant (p : ResourceProof (constantLimits scope) a left)
    (q : ResourceProof (constantLimits scope) b right) :
    SequenceProof (constantLimits scope) a left b right := by
  refine ⟨p,q,⟨⟨True.intro,?_⟩,?_⟩⟩
  · obtain ⟨c,n,h⟩ := p.accepted.1.2
    obtain ⟨d,m,k⟩ := q.accepted.1.2
    refine ⟨c+d,max n m,fun x ok => ?_⟩
    rw [Nat.add_mul]
    exact Nat.add_le_add (h x (Nat.le_trans (Nat.le_max_left _ _) ok))
      (k x (Nat.le_trans (Nat.le_max_right _ _) ok))
  · exact BigO.max_bound p.accepted.2 q.accepted.2

end LeanC.CExpr
