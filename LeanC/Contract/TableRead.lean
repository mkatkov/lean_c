import LeanC.Contract.Table
import LeanC.StaticConstruction

/-! What transfers from a registered table writer to the enclosing load?
The load changes the observed result even on an unchanged input domain.
Use the existing reference, source charges and admission for the expression. -/
namespace LeanC
open Contracts Contracts.Table Clight Native.Static
open CFunc.VerifiedSteps (Published published_iff)

variable {lit : CheckedStaticLiteral} {u : Contents lit → Contents lit}
    {o : Contents lit → Int} {b : Returning lit u o}
    {limits : DraftCtx} {ready : Admitted b limits.requiresCost}
    {c : TableContract lit} {p : CProgram.{0}} {slot : Nat}
    {I : Type} {values : I → Contents lit} {index : I → Cell lit}

namespace Contracts.TableRead

abbrev scopeOf (p : CProgram.{0}) := (programFuncs p).map CFunc.signature

def reference {need} {ready : Admitted b need}
    (found : programFindFunc p slot = some (.withSteps b ready)) :
    Copy.Callee (scopeOf p) :=
  (show callResolves p slot Copy.Signature (CFunc.withSteps.{0} b ready).declaredTime
      (CFunc.withSteps.{0} b ready).declaredMem from
    ⟨_,found,funcMatchesCall_refl _⟩).ref

abbrev Runs (lit : CheckedStaticLiteral) := TableRun lit → Prop
abbrev Extra (lit : CheckedStaticLiteral) := Runs lit → Prop

/-- The behavior of the actual read, before imposing any desired clause. -/
def loaded (b : Returning lit u o) (values : I → Contents lit) (index : I → Cell lit) :
    Runs lit := fun r => ∃ i, r =
      ⟨(),values i,Copy.result b values index i,u (values i),destinations b.action⟩

/-- Restrict the input and observe the cell selected by the returned index.
A missing index gives no observation. The selection proof below rules that
out on the caller's domain. -/
def project (values : I → Contents lit) (rs : Runs lit) : Runs lit :=
  fun r => ∃ (x : TableRun lit) (j : Cell lit), rs x ∧ (∃ i, x.initial = values i) ∧
    x.result = j.val ∧ r = {x with result := x.final j}

theorem project_eq (allowed : ∀ i, c.requires () (values i))
    (selected : ∀ i, (b.run (values i)).2 = (index i).val) :
    project values (runs b (c.requires ())) = loaded b values index := by
  funext r
  apply propext
  constructor
  · rintro ⟨_,j,⟨s,_,rfl⟩,⟨i,eq⟩,returned,rfl⟩
    change s = values i at eq
    subst s
    have same : j = index i := Fin.ext (Int.ofNat_inj.mp (returned.symm.trans (selected i)))
    subst j
    exact ⟨i,rfl⟩
  · rintro ⟨i,rfl⟩
    exact ⟨_,index i,⟨values i,allowed i,rfl⟩,⟨i,rfl⟩,selected i,rfl⟩

/-- Retain every extension. The return observed in the original history
is the subscript. The caller observes the post-call cell at that subscript. -/
def readSpec (c : TableContract lit) (values : I → Contents lit) : TableContract lit where
  requires _ s := ∃ i, s = values i
  ensures _ s z t := ∃ j : Cell lit, c.ensures () s j.val t ∧ z = t j
  modifies := c.modifies
  history r := ∃ j : Cell lit, c.history {r with result := j.val} ∧ r.result = r.final j
  time n := c.time n + 3
  memory := c.memory
  extensions := c.extensions

end Contracts.TableRead

open Contracts.TableRead

/-- The proof retains the actual program slot and the original joint
admission. The context charges the enclosing load in addition to the call. -/
structure CExpr.VerifiedTableRead (ctx : ScopedDraft (scopeOf p)) (c : TableContract lit)
    (found : programFindFunc p slot = some (.withSteps b ready))
    (values : I → Contents lit) (index : I → Cell lit) : Prop where
  published : Published p slot limits c
  allowed : ∀ i, c.requires () (values i)
  prepared : Copy.Prepared b (reference found) values index ctx
  checked :
    let e := Copy.read b prepared.admitted (reference found)
    CContext.Satisfies ctx (readSpec c values) writes (loaded b values index)
      (exprTimeCost e) (exprMemCost e) (e.operationCharges none)

/-- The source checks that remain when adding an arbitrary resource
to a verified subscript. All earlier context and semantic obligations
survive. In particular a generous limit cannot excuse a cheap call price. -/
theorem CExpr.VerifiedTableRead.limiting_iff
    {found : programFindFunc p slot = some (.withSteps b ready)}
    {ctx : ScopedDraft (scopeOf p)}
    (h : CExpr.VerifiedTableRead ctx c found values index)
    {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
    (law : SourceLaw R) (limit : R) :
    let ref := reference found
    let f := CFunc.withSteps.{0} b h.prepared.admitted
    CExpr.VerifiedTableRead (ctx.limiting prices law limit) c found values index ↔
      law.covers (f.price .steps 0 prices)
        (prices.invoke (scopeOf p) ⟨ref.toNat,f.signature,f.declaredTime,f.declaredMem⟩) ∧
      law.covers ((Copy.call b h.prepared.admitted ref).operationCharges none prices) limit ∧
      law.covers ((Copy.read b h.prepared.admitted ref).operationCharges none prices) limit := by
  intro ref f
  constructor
  · intro use
    exact ⟨(use.prepared.accounted 0).2,use.prepared.invocation.additional.2,
      use.prepared.resources.additional.2⟩
  · rintro ⟨price,call,read⟩
    have k := h.prepared
    exact ⟨h.published,h.allowed,⟨k.admitted,k.domain,k.valid,k.selected,
      .derive k.invocation.accepted ⟨k.invocation.additional,call⟩,(fun n => ⟨k.accounted n,price⟩),
      .derive k.resources.accepted ⟨k.resources.additional,read⟩⟩,
      ⟨h.checked.toHolds,h.checked.accepted,h.checked.additional,read⟩⟩

namespace Contracts.TableRead

variable (found : programFindFunc p slot = some (.withSteps b ready))
    (pub : Published p slot limits c)
    (allowed : ∀ i, c.requires () (values i))
    (select : ∀ i z t, c.ensures () (values i) z t → z = (index i).val)

include found pub allowed select

theorem selected (i : I) : (b.run (values i)).2 = (index i).val :=
  select i _ _ (((published_iff found).mp pub).checked.ensures _ ⟨_,allowed i,rfl⟩)

/-- To request any clause on the expression, ask the callee for its
preimage under the observation. This works even for clauses comparing
several runs, without a downward-closure assumption. -/
theorem request_iff (q : Extra lit) :
    Published p slot limits (c.extend (fun rs => q (project values rs))) ↔
      q (loaded b values index) := by
  rw [published_iff found,CFunc.VerifiedSteps.extend_iff,
    project_eq allowed (selected found pub allowed select)]
  exact and_iff_right ((published_iff found).mp pub)

variable {ctx : ScopedDraft (scopeOf p)}

/-- After exact lookup, the caller owes precisely its original joint
admission and the extension proofs on the projected behavior. In particular
a priced call still needs coverage of the stored body. -/
theorem propagation_iff [Nonempty I] (paid : Admitted b ctx.requiresCost) :
    let ref := reference found
    let e := Copy.read b paid ref
    CExpr.VerifiedTableRead ctx c found values index ↔
      CExpr.ResourceProof ctx (Copy.call b paid ref) ∧
      (CFunc.withSteps.{0} b paid).Accounted ctx ref.toNat ∧
      CExpr.ResourceProof ctx e ∧
      ∀ q ∈ c.extensions, q (project values (runs b (c.requires ()))) := by
  intro ref e
  have h := (published_iff found).mp pub
  have eq := selected found pub allowed select
  rw [project_eq allowed eq]
  constructor
  · rintro ⟨_,_,prepared,checked⟩
    exact ⟨prepared.invocation,prepared.accounted,prepared.resources,checked.extensions⟩
  · rintro ⟨inv,accounted,resources,extra⟩
    obtain ⟨accepted,additional⟩ := (ctx.admits_iff _).mp resources.admission
    refine ⟨pub,allowed,Copy.prepare b ref values index paid (fun i => h.valid _ (allowed i)) eq
      inv resources accounted,⟨⟨?_,?_,?_,?_,?_,?_,extra⟩,accepted,additional⟩⟩
    · rintro _ _ ⟨i,rfl⟩
      exact ⟨_,⟨i,rfl⟩,rfl,rfl⟩
    · rintro _ ⟨i,rfl⟩
      exact ⟨i,rfl⟩
    · rintro _ ⟨i,rfl⟩
      refine ⟨index i,?_,rfl⟩
      rw [← eq i]
      exact h.checked.ensures _ ⟨_,allowed i,rfl⟩
    · rintro _ ⟨i,rfl⟩
      exact h.checked.modifies ⟨(),values i,(b.run (values i)).2,u (values i),destinations b.action⟩
        ⟨_,allowed i,rfl⟩
    · rintro _ ⟨i,rfl⟩
      refine ⟨index i,?_,rfl⟩
      rw [← eq i]
      exact h.checked.history _ ⟨_,allowed i,rfl⟩
    · intro n
      obtain ⟨bt,bm,_,_,et,em⟩ := Copy.costs b paid ref n
      have bound := h.checked.bounds n
      change (CFunc.withSteps.{0} b paid).declaredTime n ≤ c.time n ∧
        (CFunc.withSteps.{0} b paid).declaredMem n ≤ c.memory n at bound
      change exprTimeFn (Copy.read b paid ref) n ≤ c.time n + 3 ∧
        exprMemFn (Copy.read b paid ref) n ≤ c.memory n
      rw [bt,bm] at bound
      rw [et,em]
      omega

end Contracts.TableRead
end LeanC
