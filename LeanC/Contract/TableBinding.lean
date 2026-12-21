import LeanC.Contract.TableRead

/-! Executable resolution of a published table writer. The registry
already stores the writer's action on all states and observation. -/
namespace LeanC.CFunc.VerifiedSteps.Published
open LeanC.Clight LeanC.Native.Static LeanC.Contracts.Table LeanC.Contracts.TableRead

variable {lit : CheckedStaticLiteral} {p q : CProgram.{0}} {slot next : Nat}
    {ctx : DraftCtx} {c : TableContract lit}

theorem transport (same : programFindFunc p slot = programFindFunc q next) :
    Published p slot ctx c ↔ Published q next ctx c := by
  unfold Published
  rw [same]

/-- Choose the existing typed producer by inspecting the exact slot.
All casts are justified by publication at that slot. -/
def resolve (h : Published p slot ctx c) :
    {f : Copy.Producer (scopeOf p) lit //
      ∃ ok : VerifiedSteps ctx c f.body,
        programFindFunc p slot = some ok.definition ∧ f.slot.toNat = slot} := by
  cases found : programFindFunc p slot with
  | none =>
    apply False.elim
    obtain ⟨_,_,_,_,eq⟩ := h
    cases found.symm.trans eq
  | some fn =>
    cases fn with
    | @withSteps table u o body need ready =>
      have same : table = lit ∧ need = ctx.requiresCost := by
        obtain ⟨_,_,_,_,eq⟩ := h
        have fields := CFunc.withSteps.inj (programFindFunc_unique found eq)
        exact ⟨fields.1,fields.2.2.2.2⟩
      obtain ⟨rfl,rfl⟩ := same
      exact ⟨⟨reference found,body⟩,(published_iff found).mp h,rfl,rfl⟩
    | _ =>
      apply False.elim
      obtain ⟨_,_,_,_,eq⟩ := h
      cases programFindFunc_unique found eq

variable (h : Published p slot ctx c)

def producer := h.resolve.val

theorem verified : VerifiedSteps ctx c h.producer.body := by
  obtain ⟨ok,_⟩ := h.resolve.property
  exact ok

theorem found : programFindFunc p slot = some h.verified.definition :=
  h.resolve.property.elim fun _ a => a.1

theorem position : h.producer.slot.toNat = slot :=
  h.resolve.property.elim fun _ a => a.2

variable {I : Type} [Nonempty I] {values : I → Contents lit} {index : I → Cell lit}
    (allowed : ∀ i, c.requires () (values i))
    (select : ∀ i z t, c.ensures () (values i) z t → z = (index i).val)
    (work cells : Nat)

abbrev budget (p : CProgram.{0}) (work cells : Nat) :=
  (ScopedDraft.empty (scopeOf p)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

include allowed select

/-- Check the actual read under the caller's caps. Extension requirements
on the loaded result are pulled back to the original writer's slot. -/
theorem read_iff :
    CExpr.VerifiedTableRead (budget p work cells) c h.found values index ↔
      5 * Copy.writes h.producer.body.action + 7 ≤ work ∧ lit.source.count ≤ cells ∧
      ∀ q ∈ c.extensions, Published p slot ctx (c.extend (fun rs => q (project values rs))) := by
  have fits := Copy.fits_iff h.producer.body (reference h.found) values index work cells
  constructor
  · intro read
    have bounds := (fits.mp read.prepared).2.2.2.2
    exact ⟨bounds.1,bounds.2,fun q hq => (request_iff h.found h allowed select q).mpr
      (read.checked.extensions _ hq)⟩
  · rintro ⟨time,space,extra⟩
    have prep := fits.mpr ⟨h.verified.admitted.writable,inferInstance,
      fun i => h.verified.valid _ (allowed i),selected h.found h allowed select,time,space⟩
    apply (propagation_iff h.found h allowed select prep.admitted).mpr
    exact ⟨prep.invocation,prep.accounted,prep.resources,
      fun q member => ((published_iff h.found).mp (extra q member)).checked.extensions
        (fun rs => q (project values rs)) (.head _)⟩

/-- Uniform admission for any provider meeting the advertised bounds.
The read price includes dispatch and the load, derived by Copy.costs. -/
theorem read (time : c.time 0 + 3 ≤ work) (space : c.memory 0 ≤ cells)
    (extra : ∀ q ∈ c.extensions, Published p slot ctx (c.extend (fun rs => q (project values rs)))) :
    CExpr.VerifiedTableRead (budget p work cells) c h.found values index := by
  have bounds := h.verified.checked.bounds 0
  rw [(Copy.body_costs h.producer.body 0).1,(Copy.body_costs h.producer.body 0).2] at bounds
  exact (h.read_iff allowed select work cells).mpr ⟨by omega,Nat.le_trans bounds.2 space,extra⟩

end LeanC.CFunc.VerifiedSteps.Published

namespace LeanC.CExpr.VerifiedTableRead
open LeanC.Clight LeanC.Native.Static LeanC.Contracts.Table LeanC.Contracts.TableRead

variable {lit : CheckedStaticLiteral} {p : CProgram.{0}} {slot : Nat}
    {ctx : ScopedDraft (scopeOf p)} {limits : DraftCtx} {c : TableContract lit}
    {u : Contents lit → Contents lit} {o : Contents lit → Int} {b : Returning lit u o}
    {ready : Admitted b limits.requiresCost}
    {found : programFindFunc p slot = some (.withSteps b ready)}
    {I : Type} {values : I → Contents lit} {index : I → Cell lit}

/-- The registered call is the subscript of this very expression. -/
def expression (h : VerifiedTableRead ctx c found values index) :=
  Copy.read b h.prepared.admitted (reference found)

theorem calls (h : VerifiedTableRead ctx c found values index) :
    (exprCalls h.expression).map CallSite.slot = [slot] := rfl

end LeanC.CExpr.VerifiedTableRead
