import LeanC.Contract.Refinement
import LeanC.Contract.Scalar
import LeanC.Contract.Table

/-! Provider substitution for checked scalar calls. A caller names an import
and supplies typed operands. Each replacement must publish the requested
behavior at that slot and meet the caller's resource requirements. -/
namespace LeanC.Contracts.Scalar
open Clight CExpr.ComputesScalar Native.IntegerCall

variable {ds : List ScalarDecl} {r : ScalarDecl} {I : Type}
    {p : CProgram.{0}} {slot : Nat} {offered required : Spec ds r}
    {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}

/-- Change the advertised contract, preserving lookup of the actual body. -/
theorem Published.refine (pub : Published p slot offered)
    (rel : offered.Refines required (fun _ _ => False)) : Published p slot required := by
  obtain ⟨_,_,_,_,_,_,found,meets⟩ := pub
  exact (lookup_iff found).mpr (rel meets)

/-- Executable bindings keep their original selector. No new choice of a
body or input witness is needed to meet the caller's contract. -/
def Binding.refine (f : Binding p slot offered)
    (rel : offered.Refines required (fun _ _ => False)) : Binding p slot required :=
  {f with published := f.published.refine rel
          select := fun xs ok =>
            f.select xs ((rel.domain ((lookup_iff f.found).mp f.published) xs ()).mpr ok)}

variable (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))

/-- The client fixes the contract and the operands. A provider supplies
the executable binding, including a selector for every admitted tuple. -/
def Accepts (p : CProgram.{0}) (slot : Nat) (c : Spec ds r)
    {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)}
    (actuals : (j : Fin ds.length) → ScalarActual ctx I (ds.get j)) : Prop :=
  ∃ (f : Binding p slot c) (allowed : ∀ i, c.requires (scalarOperands actuals i) ()),
    CExpr.VerifiedCall (p := p) c actuals f.found (f.pick actuals allowed)
      (f.actual actuals allowed) (invocationTime actuals c) (invocationMemory actuals c)

/-- Once the caller has paid for any compatible implementation, publication
and the converted arguments are necessary and sufficient. Arbitrary
extensions still use the exact selected-run check in `call_iff`. -/
theorem accepts_iff [Nonempty I]
    (stable : ∀ q ∈ required.extensions, Hereditary q)
    (linked : ∀ j, (args j).2.2.Linked p)
    (priced : ∀ j, (args j).2.2.Accounted)
    (accept : ∀ t m, (∀ n, t.val n ≤ invocationTime args required n ∧
      m.val n ≤ invocationMemory args required n) → caller.requiresCost t m)
    (extra : ∀ f : CFunc.{0}, ∀ h : programFindFunc p slot = some f,
      ∀ sign : f.signature = CFunctionType (ScalarDecl.parameters ds) false r.type,
      let binding : callResolves p slot _ f.declaredTime f.declaredMem := ⟨f,h,sign,rfl,rfl⟩
      f.Accounted caller slot ∧ caller.requiresResources
        ((f.invoke binding.ref sign (parameterTerms id ds (fun j => (args j).2.1))).operationCharges none)) :
    Accepts p slot required args ↔
      Published p slot required ∧ ∀ i, required.requires (scalarOperands args i) () := by
  constructor
  · rintro ⟨_,allowed,use⟩
    exact ⟨use.published,allowed⟩
  · rintro ⟨pub,allowed⟩
    obtain ⟨f⟩ := pub.hasBinding
    exact ⟨f,allowed,f.verify args allowed stable linked priced accept extra⟩

end LeanC.Contracts.Scalar

namespace LeanC.CExpr.VerifiedCall
open Clight Contracts Contracts.Scalar ComputesScalar

/-- Changing the promise at an already verified use keeps the original
link and resource checks. A clause about the whole publication may fail
on the actual arguments, so require it on precisely the selected runs. -/
theorem refine_iff {ds : List ScalarDecl} {r : ScalarDecl} {I J : Type}
    {p : CProgram.{0}} {slot : Nat} {offered required : Spec ds r}
    {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {args : (j : Fin ds.length) → ScalarActual caller I (ds.get j)}
    {vs : J → ScalarDecl.Arguments ds} {y : J → r.Value}
    {limits : ScopedDraft (ds.map ScalarDecl.type)}
    {b : ScalarDecl.Body ds r vs y} {ready : b.Prepared limits.forReturn}
    {found : programFindFunc p slot = some (.withParameters b ready)}
    {pick : I → J} {actual : ∀ i, vs (pick i) = scalarOperands args i}
    {time memory : Nat → Nat}
    (h : VerifiedCall (p := p) offered args found pick actual time memory)
    (rel : offered.Refines required (fun _ _ => False)) :
    VerifiedCall (p := p) required args found pick actual time memory ↔
      ∀ q ∈ required.extensions, q (graph (scalarOperands args) (fun i => y (pick i))) := by
  letI := h.domain
  have linked : ∀ j, (args j).2.2.Linked p := allArgs_iff.mp h.linked.1
  have prior := (call_iff args found h.published linked pick actual time memory).mp h
  refine (call_iff args found (h.published.refine rel) linked pick actual time memory).trans ?_
  exact ⟨fun next => next.2.2.2,fun laws => ⟨prior.1,prior.2.1,prior.2.2.1,laws⟩⟩

end LeanC.CExpr.VerifiedCall

namespace LeanC.CFunc.VerifiedSteps
open Clight Native.Static Contracts.Table

/-- Table executions are indexed by the precondition. Exact coverage
lets us reuse the same admitted sequence and every resource proof. -/
theorem Published.refine {lit : CheckedStaticLiteral} {ctx : DraftCtx} {p : CProgram.{0}}
    {slot : Nat} {offered required : TableContract lit}
    (pub : Published p slot ctx offered) (rel : offered.Refines required writes) :
    Published p slot ctx required := by
  obtain ⟨_,_,body,h,found⟩ := pub
  have domain := rel.domain h.checked.toHolds ()
  have same : offered.requires () = required.requires () :=
    funext fun s => propext (domain s)
  apply (published_iff (b := body) (ready := h.admitted) found).mpr
  refine ⟨h.admitted,same ▸ h.domain,fun s ok => h.valid s ((domain s).mpr ok),?_⟩
  rw [← same]
  exact h.checked.refine rel

end LeanC.CFunc.VerifiedSteps
