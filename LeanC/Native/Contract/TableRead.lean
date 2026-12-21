import LeanC.Contract.TableRead
import LeanC.Native.Contract.Nested
import LeanC.Native.CallIndex

/-! Verification of the subscript with the callee's writes decoded from
the history of the caller's own delivered Clight statement. -/
namespace LeanC
open Clight Native Native.Static Native.Resource
open Contracts Contracts.Table Contracts.TableRead
open CFunc.VerifiedSteps (Published published_iff)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Native.TableRead

variable {lit : CheckedStaticLiteral} {u : Contents lit → Contents lit}
    {o : Contents lit → Int} {b : Returning lit u o}
    {limits : DraftCtx} {ready : Admitted b limits.requiresCost}
    {c : TableContract lit} {p : CProgram.{0}} {slot : Nat}
    {I : Type} {values : I → Contents lit} {index : I → Cell lit}
    (found : programFindFunc p slot = some (.withSteps b ready))
    (pub : Published p slot limits c)
    (allowed : ∀ i, c.requires () (values i))
    (select : ∀ i z t, c.ensures () (values i) z t → z = (index i).val)

include found pub allowed select

theorem exact_projection (xi : ExternalCalls) :
    project values (WriteHistory.observed ready (scopeOf p).length xi (c.requires ())) =
      loaded b values index := by
  rw [WriteHistory.exact_history _ _ _ _ ((published_iff found).mp pub).valid]
  exact project_eq allowed (selected found pub allowed select)

/-- A clause on the projected Clight observations is exactly the
corresponding strengthened request at the original program slot. -/
theorem request (xi : ExternalCalls) (q : Contracts.TableRead.Extra lit) :
    Published p slot limits (c.extend (fun rs => q (project values rs))) ↔
      q (project values (WriteHistory.observed ready (scopeOf p).length xi (c.requires ()))) := by
  rw [exact_projection found pub allowed select]
  exact request_iff found pub allowed select q

end Native.TableRead

namespace CExpr.VerifiedTableRead

variable {lit : CheckedStaticLiteral} {u : Contents lit → Contents lit}
    {o : Contents lit → Int} {b : Returning lit u o}
    {limits : DraftCtx} {ready : Admitted b limits.requiresCost}
    {c : TableContract lit} {p : CProgram.{0}} {slot : Nat}
    {I : Type} {values : I → Contents lit} {index : I → Cell lit}
    {found : programFindFunc p slot = some (.withSteps b ready)}
    {ctx : ScopedDraft (scopeOf p)}

/-- Every input has a matching memory. The value, final contents and
ordered writes all refer to this same execution. The dispatch and
resumption surround the recorded callee steps. Keep all target limits. -/
theorem implements (h : VerifiedTableRead ctx c found values index)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (i : I) (xi : ExternalCalls) :
    let slots := (scopeOf p).length
    let ge := globalenv (Copy.linked slots ready)
    let init := fun m => Initialized ge (poolId slots 0) lit.source m (tempId 0) (values i)
    let code := (h.prepared.covered size extras tick).deliver.val
    (∃ m, init m) ∧ ∀ m, init m → ∀ fn k le,
      let start := state.State fn code k empty_env le m
      Total xi ge start fun xs last =>
        Actual xi ge start xs last ∧
        (∃ r after out,
          loaded b values index r ∧
          r.initial = values i ∧ last = .State fn .Sskip k empty_env out after ∧
          HoldsInt out (tempId slots) lit.source.element.kind r.result ∧
          Initialized ge (poolId slots 0) lit.source after (tempId 0) r.final ∧
          ∀ js, WriteHistory.Nested xi ge lit (tempId 0) xs last js ↔ js = r.history) ∧
        events xs = E0 ∧ Budget start xs last (3 * Copy.writes b.action + 7) 0 0 ∧
        extras.Holds (Index.context (h.prepared.operand size extras (tempId 0) tick)).store
          (size i) start xs last := by
  intro slots ge init code
  have link := (Copy.initialized slots ready).2
  refine ⟨Copy.covers ready slots _ (h.prepared.valid i),?_⟩
  intro m live fn k le start
  apply Total.weaken (h.prepared.implements size extras _ tick xi fn k le
    link (PTree.gempty _ _) live).record
  rintro xs last ⟨path,⟨after,rfl,_,final⟩,result,quiet,budget,extra⟩
  refine ⟨path,⟨_,_,_,⟨i,rfl⟩,rfl,rfl,result,final,?_⟩,quiet,budget,extra⟩
  intro js
  exact WriteHistory.nested_iff ready link live path js

end CExpr.VerifiedTableRead
end LeanC
