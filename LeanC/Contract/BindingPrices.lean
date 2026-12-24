import LeanC.Program
import LeanC.Contract.SizedCall

/-! Substituting installed activation prices in a binding. The provider's
measured size is an input to the resource proof. Relating that size to
the actual arguments is a separate semantic premise. -/
namespace LeanC

variable {R : Type} [CResourceType R] [CResource R]

/-- Changing call prices only outside an expression's inventory preserves
its complete charge, including calls nested in arguments or branches. -/
theorem CExpr.resource_congr_calls {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (e : CExpr Γ α) (model : SourceCharges R) (calls : List Type → CallSite → R)
    (agree : ∀ site ∈ exprCalls e,
      calls (CContext.bindings Γ) site = model.invoke (CContext.bindings Γ) site) :
    e.resource (localCharge {model with invoke := calls}) = e.resource (localCharge model) := by
  induction e <;> simp only [exprCalls,List.mem_append,List.mem_cons] at agree
  case invoke callee args dt dm ih =>
    rw [resource,resource,localCharge,localCharge]
    have same := agree _ (.inl rfl)
    simp only [same]
    apply congrArg (fun xs => List.foldr CResource.seqCombine _ xs)
    apply congrArg List.ofFn
    funext i
    apply ih i
    intro s hs
    exact agree s (.inr (List.mem_flatten.mpr ⟨_,List.mem_ofFn.mpr ⟨i,rfl⟩,hs⟩))
  case tern g t f ig it' ie =>
    rw [resource,resource,ig (fun s h => agree s (.inl (.inl h))),
      it' (fun s h => agree s (.inl (.inr h))),ie (fun s h => agree s (.inr h))]
  case binop l r | shift l r | ptrAdd l r | indexAt l r =>
    rw [resource,resource,l (fun s h => agree s (.inl h)),r (fun s h => agree s (.inr h))]
    rfl
  all_goals first | rfl | (rename_i ih; rw [resource,resource,ih agree]; rfl)

namespace LocalBinding
variable {gs ts : List Type} {α β : Type} [IsCType α] [IsCType β]

/-- Every recorded use must resolve, including repeated occurrences.
The registry supplies a model at the size selected by each occurrence. -/
theorem Body.usingProviders_agree (b : Body gs ts α β)
    (activation : Nat → Nat → SourceCosts) (n : Nat) (base : SourceCharges R)
    (calls : Nat → List Type → CallSite → R)
    (agree : ∀ s ∈ b.calls, ∀ k scope, calls k scope s = activation s.slot k base) :
    b.usingProviders activation n base =
      b.chargesAt (fun k => {base with invoke := calls k}) n := by
  have term {scope γ} [IsCType γ] (e : CExpr (ScopedDraft scope) γ) (k : Nat)
      (ok : ∀ s ∈ exprCalls e, ∀ j scope, calls j scope s = activation s.slot j base) :
      e.operationCharges none {base with invoke := fun _ site => activation site.slot k base} =
        e.operationCharges none {base with invoke := calls k} :=
    e.resource_congr_calls {base with invoke := calls k} _ (fun s hs => (ok s hs k _).symm)
  have rest {scope slots : List Type} (p : Locals scope slots) (z : CExpr (ScopedDraft slots) β)
      (ok : ∀ s ∈ p.fold (fun e _ => exprCalls e) List.append (exprCalls z),
        ∀ k scope, calls k scope s = activation s.slot k base) :
      p.fold (fun e size => e.operationCharges none {base with invoke := fun _ site => activation site.slot (size n) base})
        CResource.seqCombine (z.operationCharges none {base with invoke := fun _ site => activation site.slot n base}) =
      p.fold (fun e size => e.operationCharges none {base with invoke := calls (size n)})
        CResource.seqCombine (z.operationCharges none {base with invoke := calls n}) := by
    induction p with
    | done => exact term z n ok
    | save e size more ih =>
      simp only [Locals.fold] at ok ⊢
      exact congr (congrArg CResource.seqCombine
        (term e (size n) (fun s hs => ok s (List.mem_append_left _ hs))))
        (ih z (fun s hs => ok s (List.mem_append_right _ hs)))
  have left := term b.first n (fun s hs => agree s (List.mem_append_left _ hs))
  have right := rest b.more b.second (fun s hs => agree s (List.mem_append_right _ hs))
  exact congrArg (fun x => CResource.seqCombine x (base.returning ts.length))
    (congr (congrArg CResource.seqCombine left) right)

theorem Body.usingProvider_agrees (b : Body gs ts α β)
    (activation : Nat → SourceCosts) (n : Nat) (base : SourceCharges R)
    (calls : Nat → List Type → CallSite → R)
    (agree : ∀ s ∈ b.calls, ∀ k scope, calls k scope s = activation k base) :
    b.usingProvider activation n base =
      b.chargesAt (fun k => {base with invoke := calls k}) n := by
  exact b.usingProviders_agree (fun _ => activation) n base calls agree

namespace Body
variable (b : Body gs ts α β)

theorem usingProvider_quote {site : CallSite} (single : b.calls = [site])
    (activation : Nat → SourceCosts) (n : Nat) (base : SourceCharges R) :
    b.usingProvider activation n base =
      b.chargesAt (fun k => SizedCall.quote site.slot activation id k base) n := by
  apply b.usingProvider_agrees activation n base
    (fun k => (SizedCall.quote site.slot activation id k base).invoke)
  intro s mem k scope
  rw [single,List.mem_singleton] at mem
  subst s
  exact SizedCall.quote_same site activation id k base scope

theorem usingProvider_all {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    (base : SourceCharges R) (n : Nat) {slot : Nat} {f : CFunc.{u}}
    {activation : Nat → SourceCosts} (found : programFindFunc p slot = some f)
    (uses : ∀ s ∈ b.calls, s = ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩)
    (price : f.sourceCharges = some activation) :
    b.usingProvider activation n base = b.chargesAt (spec.prices base) n := by
  apply b.usingProvider_agrees activation n base (fun k => (spec.prices base k).invoke)
  intro s hs k scope
  rw [uses s hs]
  exact (spec.lookupPrice base k found (spec.definition found) scope).trans
    (CFunc.price_exact _ _ _ _ price)

theorem usingProvider_eq {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    (base : SourceCharges R) (n : Nat) {slot : Nat} {f : CFunc.{u}}
    {activation : Nat → SourceCosts} (found : programFindFunc p slot = some f)
    (single : b.calls = [⟨slot,f.signature,f.declaredTime,f.declaredMem⟩])
    (price : f.sourceCharges = some activation) :
    b.usingProvider activation n base = b.chargesAt (spec.prices base) n :=
  b.usingProvider_all spec base n found (by simp [single]) price

end Body
end LocalBinding
end LeanC
