import LeanC.Contract.Join
import LeanC.Contract.Observation
import LeanC.OperationSequence

/-! Substitution in ordered computations. Semantic clauses apply to sets
of runs. Resource requirements apply to the original source operations.
Family proofs supply the observations and any internal call evidence. -/
namespace LeanC
namespace Contracts.Sequence
open Composition

variable {I S L : Type}

/-- Pointwise guarantees give a superset of the actual runs. In particular,
this set can contain combinations ruled out by relational extensions. -/
def permitted (a : Spec I S L) : Runs I S L := a.permits writes

theorem subset {a : Spec I S L} {rs : Runs I S L} {t m}
    (h : Holds a writes rs t m) : ∀ r, rs r → permitted a r :=
  h.permitted

/-- Exact criterion for reasoning by *arbitrary* behavior inclusions.
Necessity uses a silent identity prefix. This quantifies over abstract
behaviors and does not assert that every subset implements a contract. -/
theorem inclusion_iff (q : Clause I Int S (List L)) :
    Hereditary q ↔
    ∀ (a b u v : Runs I S L), (∀ r, u r → a r) → (∀ r, v r → b r) →
      q (join pass a (fun _ => b)) → q (join pass u (fun _ => v)) := by
  constructor
  · rintro h a b u v ha hb
    apply h
    rintro _ ⟨x,y,z,hx,hy,i,s,out,rfl⟩
    exact ⟨x,y,z,ha _ hx,hb _ hy,i,s,out,rfl⟩
  · intro rule large small sub
    let silent : Runs I S L := fun r => r.final = r.initial ∧ r.history = []
    have identity (rs : Runs I S L) : join pass silent (fun _ => rs) = rs := by
      funext r
      apply propext
      constructor
      · rintro ⟨x,y,z,⟨unchanged,empty⟩,hy,i,s,out,rfl⟩
        have eq : y.result = z := Option.some.inj out
        rw [← i,← unchanged,← s,← eq,empty,List.nil_append]
        exact hy
      · exact fun hr => ⟨⟨r.input,r.initial,0,r.initial,[]⟩,r,r.result,
          ⟨rfl,rfl⟩,hr,rfl,rfl,rfl,rfl⟩
    simpa only [identity] using rule silent large silent small (fun _ h => h) sub

variable {a b : Spec I S L} {u v : Runs I S L}
    {scope : List Type} {ctx : ScopedDraft scope}
    {α β : Type} [IsCType α] [IsCType β]
    {e : CExpr (ScopedDraft scope) α} {f : CExpr (ScopedDraft scope) β}

/-- Return the second result and join the ordered histories.
Only reusable scratch space is counted here. -/
def spec (a b : Spec I S L) (extra : List (Clause I Int S (List L))) :=
  combined pass a (fun _ => b) b.time b.memory extra

/-- The two source proofs fix the observations in a family application.
For reusable scratch, the exact remaining obligations are admission of
the pair and the caller's clauses on the actual composed behavior. -/
theorem satisfies_iff
    (first : CContext.Satisfies ctx a writes u (exprTimeCost e) (exprMemCost e)
      (e.operationCharges none))
    (second : CContext.Satisfies ctx b writes v (exprTimeCost f) (exprMemCost f)
      (f.operationCharges none))
    (next : ∀ i s x m, a.requires i s → a.ensures i s x m → b.requires i m)
    (extra : List (Clause I Int S (List L))) :
    CContext.Satisfies ctx (spec a b extra) writes (join pass u (fun _ => v))
      (CExpr.sequenceCost e none f none CExpr.work ⟨fun _ => 1⟩)
      (CExpr.sequenceCost e none f none CExpr.scratch CResource.zero)
      (SourceCosts.seq (e.operationCharges none) (f.operationCharges none)) ↔
    CExpr.SequenceProof ctx e none f none ∧ ∀ q ∈ extra, q (join pass u (fun _ => v)) := by
  constructor
  · intro h
    exact ⟨⟨.derive ((ctx.standardAdmits_iff e).mpr first.accepted) first.additional,
      .derive ((ctx.standardAdmits_iff f).mpr second.accepted) second.additional,
      h.accepted,h.additional⟩,h.extensions⟩
  · rintro ⟨paid,laws⟩
    have base := compose (b := fun _ => b) (right := fun _ => v)
      (wb := fun _ => exprTimeCost f) (mb := fun _ => exprMemCost f)
      (extra := []) (fun _ => true) pass false (fun _ => ⟨rfl,rfl⟩)
      first.toHolds (fun _ => second.toHolds) next
      (fun _ _ _ _ _ _ _ _ _ => ⟨_,rfl⟩) (by intro _ h; cases h)
    refine ⟨⟨base.covers,base.allowed,base.ensures,base.modifies,base.history,?_,laws⟩,
      paid.accepted,paid.additional⟩
    intro n
    change (e.resource CExpr.work).val n + (f.resource CExpr.work).val n ≤ a.time n + b.time n ∧
      max ((e.resource CExpr.scratch).val n) ((f.resource CExpr.scratch).val n) ≤
        max (a.memory n) (b.memory n)
    rw [(e.standard n).1,(e.standard n).2,(f.standard n).1,(f.standard n).2]
    exact ⟨Nat.add_le_add (first.bounds n).1 (second.bounds n).1,
      max_mono (first.bounds n).2 (second.bounds n).2⟩

/-- For a hereditary clause, prove the caller's requirement once on
the composed permitted runs. The operands can have different contracts.
Coverage of the sequence still requires the next entry condition. -/
theorem substitute {t m t' m'} (first : Holds a writes u t m)
    (second : Holds b writes v t' m') (q : Clause I Int S (List L))
    (closed : Hereditary q) (proof : q (join pass (permitted a) (fun _ => permitted b))) :
    q (join pass u (fun _ => v)) :=
  (inclusion_iff q).mp closed _ _ _ _ (subset first) (subset second) proof

/-- The visible outcome may be fixed even when the intermediate state,
final state or full write history is ambiguous. -/
theorem exact_observations {t m t' m'} (first : Holds a writes u t m)
    (second : Holds b writes v t' m')
    (next : ∀ i s x mid, a.requires i s → a.ensures i s x mid → b.requires i mid)
    {V : Type} {view : Run I Int S (List L) → V}
    (fixed : Determines (join pass (permitted a) (fun _ => permitted b)) view) :
    observations view (join pass u (fun _ => v)) =
      observations view (join pass (permitted a) (fun _ => permitted b)) := by
  refine observations_eq_of ?_ ?_ fixed
  · rintro _ ⟨x,y,z,hx,hy,i,s,out,rfl⟩
    exact ⟨x,y,z,subset first _ hx,subset second _ hy,i,s,out,rfl⟩
  intro r h
  have pre : a.requires r.input r.initial := by
    obtain ⟨_,_,_,hx,_,_,_,_,rfl⟩ := h
    exact hx.1
  obtain ⟨x,hx,i,s⟩ := first.covers _ _ pre
  obtain ⟨y,hy,j,w⟩ := second.covers _ _
    (next _ _ _ _ (first.allowed _ hx) (first.ensures _ hx))
  exact ⟨_,⟨x,y,_,hx,hy,j,w,rfl,rfl⟩,i,s⟩

/-- Coverage recovers the reverse inclusion when the allowed *composite*
run is unique at each entry. Intermediate states may still be ambiguous.
This permits arbitrary clauses, including ones demanding existence. -/
theorem exact_join {t m t' m'} (first : Holds a writes u t m)
    (second : Holds b writes v t' m')
    (next : ∀ i s x mid, a.requires i s → a.ensures i s x mid → b.requires i mid)
    (unique : deterministic (join pass (permitted a) (fun _ => permitted b))) :
    join pass u (fun _ => v) = join pass (permitted a) (fun _ => permitted b) := by
  exact observations_id_injective (exact_observations first second next unique)

end Contracts.Sequence

variable {R : Type} [CResourceType R] [CResource R]

/-- The exact condition for a joint cap to imply both local caps at
the model level. Checking zero on each side suffices by monotonicity. -/
theorem SourceLaw.joint_implies_parts_iff (law : SourceLaw R) :
    (∀ x y cap, law.covers (CResource.seqCombine x y) cap →
      law.covers x cap ∧ law.covers y cap) ↔
    (∀ x, law.covers x (CResource.seqCombine x CResource.zero)) ∧
    (∀ y, law.covers y (CResource.seqCombine CResource.zero y)) := by
  constructor
  · intro h
    exact ⟨fun x => (h x _ _ (law.refl _)).1,fun y => (h _ y _ (law.refl _)).2⟩
  · rintro ⟨l,r⟩ x y cap ok
    exact ⟨law.trans (l x) (law.trans (law.seq (law.refl x) (law.empty y)) ok),
      law.trans (r y) (law.trans (law.seq (law.empty x) (law.refl y)) ok)⟩

namespace CExpr

variable {scope : List Type} {ctx : ScopedDraft scope}
    {α β : Type} [IsCType α] [IsCType β]
    {e : CExpr (ScopedDraft scope) α} {f : CExpr (ScopedDraft scope) β}
    {lhs rhs : Option (StoreRhs scope)}

/-- A resource author can check these three inequalities on advertised
prices once. Replacements may be cheaper. The premise on the old context
retains its earlier checks, including mandatory time and scratch. -/
theorem SequenceProof.limit_substitute (paid : CExpr.SequenceProof ctx e lhs f rhs)
    (prices : SourceCharges R)
    (law : SourceLaw R) {x y cap : R}
    (left : law.covers (e.operationCharges lhs prices) x)
    (right : law.covers (f.operationCharges rhs prices) y)
    (one : law.covers x cap) (two : law.covers y cap)
    (both : law.covers (CResource.seqCombine x y) cap) :
    CExpr.SequenceProof (ctx.limiting prices law cap) e lhs f rhs :=
  (paid.limiting_iff prices law cap).mpr
    ⟨law.trans left one,law.trans right two,law.trans (law.seq left right) both⟩

/-- If sequencing with zero covers each charge, adding a resource
to an admitted pair needs just the combined bound. Price coverage
for internal calls remains a separate obligation. -/
theorem SequenceProof.one_check (paid : CExpr.SequenceProof ctx e lhs f rhs)
    (prices : SourceCharges R) (law : SourceLaw R) (cap : R)
    (left : ∀ x, law.covers x (CResource.seqCombine x CResource.zero))
    (right : ∀ y, law.covers y (CResource.seqCombine CResource.zero y)) :
    CExpr.SequenceProof (ctx.limiting prices law cap) e lhs f rhs ↔
      law.covers (paid.charges prices) cap := by
  rw [paid.limiting_iff]
  exact ⟨fun h => h.2.2,fun h =>
    let parts := law.joint_implies_parts_iff.mpr ⟨left,right⟩
      (e.operationCharges lhs prices) (f.operationCharges rhs prices) cap h
    ⟨parts.1,parts.2,h⟩⟩

end CExpr
end LeanC
