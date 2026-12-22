import LeanC.BoundedScan
import LeanC.Func

/-!
Suppose a callee has one source activation price per input length.
Can a single use of that slot charge the activation at the actual
argument size under an arbitrary source resource? Use the existing
`coversCall` obligation on the actual activation. An existing requirement
cannot be discharged just by installing a new price.
-/

namespace LeanC.SizedCall
open BoundedScan

variable {I : Type u} {R : Type} [CResourceType R] [CResource R]
    {scope slots : List Type} {α : Type} [IsCType α]

/-- A local change of the call model for one use. Apply only in the
caller's scope. This does not resolve calls or check the size map. -/
def quote (slot : Nat) (body : Nat → SourceCosts) (size : I → Nat) (i : I)
    (model : SourceCharges R) : SourceCharges R :=
  { model with invoke := fun scope site =>
    if site.slot = slot then body (size i) model else model.invoke scope site }

theorem quote_same (site : CallSite) (body : Nat → SourceCosts) (size : I → Nat)
    (i : I) (model : SourceCharges R) (scope : List Type) :
    (quote site.slot body size i model).invoke scope site = body (size i) model := by
  simp [quote]

theorem quote_other (slot : Nat) (body : Nat → SourceCosts) (size : I → Nat)
    (i : I) (model : SourceCharges R) (scope : List Type) (site : CallSite)
    (other : site.slot ≠ slot) :
    (quote slot body size i model).invoke scope site = model.invoke scope site := by
  simp [quote,other]

variable {ctx : ScopedDraft scope} {site : CallSite} {body : Nat → SourceCosts}

/-- The exact additional premise for using a quote in an extended
context. A recursive or otherwise nested body must prove that its
charge under the changed model still fits that quote. -/
theorem covers_iff (size : I → Nat) (i : I) (model : SourceCharges R)
    (law : SourceLaw R) (limit : R) :
    (ctx.limiting (quote site.slot body size i model) law limit).coversCall scope site
      (body (size i)) ↔
    ctx.coversCall scope site (body (size i)) ∧
      law.covers (body (size i) (quote site.slot body size i model)) (body (size i) model) := by
  unfold ScopedDraft.limiting
  simp only [quote_same]

/-- The implicit parameter slots are charged on the same activation
as the bounded scan. -/
def activation (e : CExpr (ScopedDraft slots) α) (arity n : Nat) : SourceCosts :=
  SourceCosts.activation (charges e n) arity

theorem reprice_activation (e : CExpr (ScopedDraft slots) α) (free : exprCalls e = [])
    (arity n : Nat) (model : SourceCharges R) (calls : List Type → CallSite → R) :
    activation e arity n {model with invoke := calls} = activation e arity n model := by
  have inner : e.operationCharges none {model with invoke := calls} =
      e.operationCharges none model := CExpr.resource_no_calls model calls e free
  have same : remaining e {model with invoke := calls} n = remaining e model n := by
    induction n with
    | zero => rfl
    | succ k ih =>
      rw [remaining,remaining,inner,ih]
      rfl
  exact congrArg (fun r => CResource.seqCombine
    (CResource.seqCombine (model.store CUInt64Type) r) (model.returning arity)) same

theorem covers_activation {e : CExpr (ScopedDraft slots) α} {arity : Nat}
    (free : exprCalls e = []) (size : I → Nat) (i : I)
    (model : SourceCharges R) (law : SourceLaw R) (limit : R)
    (old : ctx.coversCall scope site (activation e arity (size i))) :
    (ctx.limiting (quote site.slot (activation e arity) size i model) law limit).coversCall
      scope site (activation e arity (size i)) := by
  refine (covers_iff ..).mpr ⟨old,?_⟩
  unfold quote
  rw [reprice_activation e free]
  exact law.refl _

open Clight CExpr

/-- A size witness for a U64 count passed at position j. Keep the
typed source expression, so that an evaluation of a different operand
cannot justify a price. The callee's contract chooses the position. -/
def CountAt {ts : List Type} (ps : CVarScope ts)
    (args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i))
    (j : Fin ts.length) (term : IntegerTerm (ScopedDraft scope) (.fixed .u64))
    (env : IntegerBindings) (n : Nat) :=
  HEq (args j) term.expr ∧ term.Evaluates env n

theorem CountAt.unique {ts : List Type} {ps : CVarScope ts}
    {args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i)}
    {j : Fin ts.length} {term : IntegerTerm (ScopedDraft scope) (.fixed .u64)}
    {env : IntegerBindings} {n m : Nat}
    (x : CountAt ps args j term env n) (y : CountAt ps args j term env m) :
    n = m :=
  Int.ofNat_inj.mp (Option.some.inj (x.2.correct.symm.trans y.2.correct))

/-- Price one occurrence of an isolated call. Reuse the expression fold
for every operand and dispatch. The context's earlier obligations still
apply to the original call, including any nested calls. A singleton
inventory prevents accidentally repricing a nested use of this slot. -/
def useCost (call : CExpr (ScopedDraft scope) α)
    (site : CallSite) (_single : exprCalls call = [site]) (body : Nat → SourceCosts)
    (n : Nat) : SourceCosts :=
  fun p => call.operationCharges none (quote site.slot body id n p)

variable {a : CExpr (ScopedDraft scope) α} {one : exprCalls a = [site]}

/-- For a call-free scan body, checking the exact use in a new model
retains all previous resource and linking obligations. Binding n to a
count argument and verifying the activation remain separate premises. -/
theorem use_iff {β : Type} [IsCType β] {probe : CExpr (ScopedDraft slots) β}
    (free : exprCalls probe = []) (arity n : Nat)
    (model : SourceCharges R) (law : SourceLaw R) (limit : R) :
    let callee := activation probe arity
    let next := ctx.limiting (quote site.slot callee id n model) law limit
    ResourceProof next a ∧ next.coversCall scope site (callee n) ↔
      ResourceProof ctx a ∧ ctx.coversCall scope site (callee n) ∧
      law.covers (useCost a site one callee n model) limit := by
  intro callee next
  constructor
  · rintro ⟨paid,covered⟩
    exact ⟨.derive paid.accepted paid.additional.1,covered.1,paid.additional.2⟩
  · rintro ⟨paid,covered,bound⟩
    exact ⟨.derive paid.accepted ⟨paid.additional,bound⟩,
      covers_activation free id n model law limit covered⟩

/-- Two uses may have different inputs even when the slot and body
coincide. Sequence their original expression paths at the respective
sizes. Both uses extend the original context. The cap must cover
their composition. The returned work and space bounds are for the
caller to check against its joint standard requirement. -/
theorem seq_fits {β : Type} [IsCType β] {b : CExpr (ScopedDraft scope) β}
    {site' : CallSite} {two : exprCalls b = [site']} {body' : Nat → SourceCosts}
    (n m : Nat) (model : SourceCharges R) (law : SourceLaw R) (limit : R)
    {needA needB : SourceRequirement} {limitA limitB : R}
    (first : let ca := (ctx.requiring needA).limiting (quote site.slot body id n model) law limitA
      ResourceProof ca a ∧ ca.coversCall scope site (body n))
    (second : let cb := (ctx.requiring needB).limiting (quote site'.slot body' id m model) law limitB
      ResourceProof cb b ∧ cb.coversCall scope site' (body' m))
    (joint : (ctx.limiting model law limit).requiresResources
      (SourceCosts.seq (useCost a site one body n) (useCost b site' two body' m))) :
    ((a.usage n).seq (b.usage m)).Fits
      ((a.resource work).val n + (b.resource work).val m)
      (max ((a.resource scratch).val n) ((b.resource scratch).val m)) ∧
    (CResource.seqCombine
      (operationPaths law (quote site.slot body id n model) a none)
      (operationPaths law (quote site'.slot body' id m model) b none)).Fits limit :=
  ⟨(first.1.bounds n).seq (second.1.bounds m),
    ((operationPaths_fits law _).seq (operationPaths_fits law _)).weaken joint.2⟩

end LeanC.SizedCall
