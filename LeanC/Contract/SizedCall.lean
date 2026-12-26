import LeanC.Contract.CallSite
import LeanC.BoundedScan
import LeanC.Func

namespace LeanC.SizedCall
open BoundedScan

variable {I : Type u} {R : Type} [CResourceType R] [CResource R]
    {scope slots : List Type} {α : Type} [IsCType α]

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

theorem reprice_scan (e : CExpr (ScopedDraft slots) α) (free : exprCalls e = [])
    (n : Nat) (model : SourceCharges R) (calls : List Type → CallSite → R) :
    charges e n {model with invoke := calls} = charges e n model := by
  have inner : e.operationCharges none {model with invoke := calls} =
      e.operationCharges none model := CExpr.resource_no_calls model calls e free
  have same : remaining e {model with invoke := calls} n = remaining e model n := by
    induction n with
    | zero => rfl
    | succ k ih =>
      rw [remaining,remaining,inner,ih]
      rfl
  exact congrArg (CResource.seqCombine (model.store CUInt64Type)) same

theorem reprice_activation (e : CExpr (ScopedDraft slots) α) (free : exprCalls e = [])
    (arity n : Nat) (model : SourceCharges R) (calls : List Type → CallSite → R) :
    activation e arity n {model with invoke := calls} = activation e arity n model := by
  exact congrArg (fun r => CResource.seqCombine r (model.returning arity))
    (reprice_scan e free n model calls)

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

/-- Bind a checked integer evaluation to its actual position in a typed
argument tuple. The declaration can be any admitted integer type. -/
def TermAt {ts : List Type} {d : IntegerDecl} (ps : CVarScope ts)
    (args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i))
    (j : Fin ts.length) (term : IntegerTerm (ScopedDraft scope) d)
    (env : IntegerBindings) (v : Int) :=
  HEq (args j) term.expr ∧ term.Evaluates env v

theorem TermAt.unique {ts : List Type} {d : IntegerDecl} {ps : CVarScope ts}
    {args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i)}
    {j : Fin ts.length} {term : IntegerTerm (ScopedDraft scope) d}
    {env : IntegerBindings} {x y : Int}
    (hx : TermAt ps args j term env x) (hy : TermAt ps args j term env y) :
    x = y :=
  Option.some.inj (hx.2.correct.symm.trans hy.2.correct)

/-- A size witness for a U64 count passed at position j. Keep the
typed source expression, so that an evaluation of a different operand
cannot justify a price. The callee's contract chooses the position. -/
abbrev CountAt {ts : List Type} (ps : CVarScope ts)
    (args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i))
    (j : Fin ts.length) (term : IntegerTerm (ScopedDraft scope) (.fixed .u64))
    (env : IntegerBindings) (n : Nat) :=
  TermAt ps args j term env n

theorem CountAt.unique {ts : List Type} {ps : CVarScope ts}
    {args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i)}
    {j : Fin ts.length} {term : IntegerTerm (ScopedDraft scope) (.fixed .u64)}
    {env : IntegerBindings} {n m : Nat}
    (x : CountAt ps args j term env n) (y : CountAt ps args j term env m) :
    n = m :=
  Int.ofNat_inj.mp (TermAt.unique x y)

variable {a : CExpr (ScopedDraft scope) α} {one : exprCalls a = [site]}

/-- Inspect the argument tuple of this invocation itself. A proof about
another expression, a missing argument or a different position cannot
stand in for the operand selected by the callee contract. -/
def integerArgument {d : IntegerDecl} (call : CExpr (ScopedDraft scope) α) (position : Nat)
    (term : IntegerTerm (ScopedDraft scope) d) (env : IntegerBindings) (value : Int) : Prop :=
  match call with
  | @CExpr.invoke _ _ _ _ ts ps _ args _ _ =>
      if h : position < ts.length then TermAt ps args ⟨position,h⟩ term env value else False
  | _ => False

theorem integerArgument.unique {d : IntegerDecl} {position : Nat}
    {term : IntegerTerm (ScopedDraft scope) d} {env : IntegerBindings} {x y : Int}
    (hx : integerArgument a position term env x) (hy : integerArgument a position term env y) :
    x = y := by
  cases a <;> simp only [integerArgument] at hx hy <;> try contradiction
  split at hx <;> rename_i h
  · rw [dite_eq_left h] at hy
    exact TermAt.unique hx hy
  · contradiction

/-- The count is the U64 specialization with a natural size. -/
abbrev argument (call : CExpr (ScopedDraft scope) α) (position : Nat)
    (term : IntegerTerm (ScopedDraft scope) (.fixed .u64)) (env : IntegerBindings) (n : Nat) : Prop :=
  integerArgument call position term env n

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
    (y : argument a position term env m) : n = m :=
  Int.ofNat_inj.mp (integerArgument.unique x y)

theorem Checked.fits (h : Checked ctx a site body position term env n time cells model law limit) :
    (a.usage n).Fits time cells ∧
    (operationPaths law (quote site.slot body id n model) a none).Fits limit := by
  have standard := (ScopedDraft.standardAdmits_iff ..).mp h.paid.accepted
  exact ⟨(a.usage_fits n).relax standard.2.1 standard.2.2,h.paid.paths⟩

/-- A published procedure can itself contain calls. A caller's local
quote must preserve the activation at this size. -/
theorem checked_of_stable_iff (one : exprCalls a = [site])
    (stable : body n (quote site.slot body id n model) = body n model) :
    Checked ctx a site body position term env n time cells model law limit ↔
      argument a position term env n ∧ ResourceProof ctx a ∧
      ctx.coversCall scope site (body n) ∧
      exprTimeFn a n ≤ time ∧ exprMemFn a n ≤ cells ∧
      law.covers (useCost a site one body n model) limit := by
  let base := ctx.requiring (fun t s => t.val n ≤ time ∧ s.val n ≤ cells)
  constructor
  · intro h
    have std := (base.standardAdmits_iff a).mp h.paid.accepted
    exact ⟨h.count,.derive ((ctx.standardAdmits_iff a).mpr std.1) h.paid.additional.1,
      h.covered.1,std.2.1,std.2.2,h.paid.additional.2⟩
  · rintro ⟨arg,paid,prior,t,s,extra⟩
    refine ⟨one,arg,.derive ((base.standardAdmits_iff a).mpr
      ⟨(ctx.standardAdmits_iff a).mp paid.accepted,t,s⟩) ⟨paid.additional,extra⟩,?_⟩
    exact (covers_iff id n model law limit).mpr ⟨prior,by rw [id_eq,stable]; exact law.refl _⟩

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
  exact checked_of_stable_iff one (reprice_activation probe free arity n model _)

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
