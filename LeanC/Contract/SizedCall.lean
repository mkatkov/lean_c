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

/-- Inspect the argument tuple of this invocation itself. A proof about
another expression, a missing argument or a different position cannot
stand in for the count at the position selected by the callee contract. -/
def argument (call : CExpr (ScopedDraft scope) α) (position : Nat)
    (term : IntegerTerm (ScopedDraft scope) (.fixed .u64)) (env : IntegerBindings) (n : Nat) : Prop :=
  match call with
  | @CExpr.invoke _ _ _ _ ts ps _ args _ _ =>
      if h : position < ts.length then CountAt ps args ⟨position,h⟩ term env n else False
  | _ => False

/-- A pointwise budget in addition to all the original context obligations.
The same size selects the standard bounds and the activation quote. -/
def budget (ctx : ScopedDraft scope) (site : CallSite) (body : Nat → SourceCosts)
    (n time cells : Nat) (model : SourceCharges R) (law : SourceLaw R) (limit : R) :=
  (ctx.requiring (fun t s => t.val n ≤ time ∧ s.val n ≤ cells)).limiting
    (quote site.slot body id n model) law limit

/-- Admission for an isolated call with the U64 argument chosen by the
callee's size convention. Prices include the caller's operands and dispatch.
The binding environment describes evaluation of the actual count. Program
lookup, validity of the other arguments and correctness of the callee's
declared bounds are separate obligations. -/
structure Checked (ctx : ScopedDraft scope) (call : CExpr (ScopedDraft scope) α)
    (site : CallSite) (body : Nat → SourceCosts) (position : Nat)
    (term : IntegerTerm (ScopedDraft scope) (.fixed .u64)) (env : IntegerBindings)
    (n time cells : Nat) (model : SourceCharges R) (law : SourceLaw R) (limit : R) : Prop where
  single : exprCalls call = [site]
  count : argument call position term env n
  paid : ResourceProof (budget ctx site body n time cells model law limit) call
  covered : (budget ctx site body n time cells model law limit).coversCall scope site (body n)

variable {position n time cells : Nat} {term : IntegerTerm (ScopedDraft scope) (.fixed .u64)}
    {env : IntegerBindings} {model : SourceCharges R} {law : SourceLaw R} {limit : R}

/-- Rechecking a fixed count operand in the same bindings cannot
select a different size by changing a budget or charge model. -/
theorem argument.unique {m : Nat} (x : argument a position term env n)
    (y : argument a position term env m) : n = m := by
  cases a <;> simp only [argument] at x y <;> try contradiction
  split at x <;> rename_i h
  · rw [dite_eq_left h] at y
    exact CountAt.unique x y
  · contradiction

theorem Checked.fits (h : Checked ctx a site body position term env n time cells model law limit) :
    (a.usage n).Fits time cells ∧
    (operationPaths law (quote site.slot body id n model) a none).Fits limit := by
  have standard := (ScopedDraft.standardAdmits_iff ..).mp h.paid.accepted
  exact ⟨(a.usage_fits n).relax standard.2.1 standard.2.2,h.paid.paths⟩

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

/-- For a call-free scan, the standard and additional caps are evaluated
at exactly the size determined by the argument. Repricing leaves all prior
requirements, including call coverage, intact. -/
theorem checked_iff {β : Type} [IsCType β] {probe : CExpr (ScopedDraft slots) β}
    (free : exprCalls probe = []) (arity : Nat) (one : exprCalls a = [site]) :
    Checked ctx a site (activation probe arity) position term env n time cells model law limit ↔
      argument a position term env n ∧ ResourceProof ctx a ∧
      ctx.coversCall scope site ((activation probe arity) n) ∧
      exprTimeFn a n ≤ time ∧ exprMemFn a n ≤ cells ∧
      law.covers (useCost a site one (activation probe arity) n model) limit := by
  let base := ctx.requiring (fun t s => t.val n ≤ time ∧ s.val n ≤ cells)
  have rule := use_iff (ctx := base) (a := a) (one := one) free arity n model law limit
  constructor
  · intro h
    obtain ⟨paid,prior,extra⟩ := rule.mp ⟨h.paid,h.covered⟩
    have std := (base.standardAdmits_iff a).mp paid.accepted
    exact ⟨h.count,.derive ((ctx.standardAdmits_iff a).mpr std.1) paid.additional,
      prior,std.2.1,std.2.2,extra⟩
  · rintro ⟨arg,paid,prior,t,s,extra⟩
    have ok : ResourceProof base a :=
      .derive ((base.standardAdmits_iff a).mpr
        ⟨(ctx.standardAdmits_iff a).mp paid.accepted,t,s⟩) paid.additional
    have used := rule.mpr ⟨ok,prior,extra⟩
    exact ⟨one,arg,used.1,used.2⟩

/-- Compose two checked calls, possibly to the same slot at different
sizes. Combine their pointwise work and scratch bounds after checking
the joint charge in the original context and the additional model. -/
theorem seq_fits {β : Type} [IsCType β] {b : CExpr (ScopedDraft scope) β}
    {site' : CallSite} {body' : Nat → SourceCosts}
    {position' m time' cells' : Nat} {term' : IntegerTerm (ScopedDraft scope) (.fixed .u64)}
    {env' : IntegerBindings} {limitA limitB : R}
    (first : Checked ctx a site body position term env n time cells model law limitA)
    (second : Checked ctx b site' body' position' term' env' m time' cells' model law limitB)
    (limit : R)
    (joint : (ctx.limiting model law limit).requiresResources
      (SourceCosts.seq (useCost a site first.single body n)
        (useCost b site' second.single body' m))) :
    ((a.usage n).seq (b.usage m)).Fits (time + time') (max cells cells') ∧
    (CResource.seqCombine
      (operationPaths law (quote site.slot body id n model) a none)
      (operationPaths law (quote site'.slot body' id m model) b none)).Fits limit :=
  ⟨first.fits.1.seq second.fits.1,
    ((operationPaths_fits law _).seq (operationPaths_fits law _)).weaken joint.2⟩

end LeanC.SizedCall

namespace LeanC.CFunc.Executable

variable {f : CFunc} {scope : List Type} {R : Type} [CResourceType R] [CResource R]

/-- A model extension must cover the stored computation at the size of
this occurrence. All earlier requirements remain in force. -/
theorem accountedAt_iff (ok : f.Executable) (ctx : ScopedDraft scope) (slot n : Nat)
    (prices : SourceCharges R) (law : SourceLaw R) (limit : R) :
    f.AccountedAt (ctx.limiting prices law limit) slot n ↔
      f.AccountedAt ctx slot n ∧ law.covers (f.price ok n prices)
        (prices.invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩) := by
  cases ok <;> rfl

/-- Without a size witness, a uniform quote must cover every activation. -/
theorem accounted_iff (ok : f.Executable) (ctx : ScopedDraft scope) (slot : Nat)
    (prices : SourceCharges R) (law : SourceLaw R) (limit : R) :
    f.Accounted (ctx.limiting prices law limit) slot ↔
      f.Accounted ctx slot ∧ ∀ n, law.covers (f.price ok n prices)
        (prices.invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩) := by
  simp only [CFunc.Accounted,ok.accountedAt_iff,forall_and]

end LeanC.CFunc.Executable
