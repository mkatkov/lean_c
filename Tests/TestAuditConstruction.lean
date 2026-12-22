import Examples.AllocationOperands
import LeanC.Native.Coverage

/-! The generic delivery record promises the caller's chosen relation.
The prepared control rule fixes the original LeanC computation. -/
namespace Tests.ConstructionAudit
open LeanC LeanC.Native LeanC.Native.Resource Examples.BodyAdmission
open CompCert4Lean.Cfrontend.Clight

/- Retain every target premise and exact code. Change the expression
   index and request only a vacuous origin predicate. -/
def reindex {I : Type} {src : CExpr DraftCtx CInt32Type}
    {correct size pre post} (c : Certified (Input := I) limits .nil src correct size pre post) :
    Certified limits .nil bad (fun _ _ => True) size pre post :=
  ⟨cost_only, c.code, c.bounds, trivial, c.execute⟩

def safe := ready.assign (fun _ => 0) .nil
def relabeled := reindex safe

theorem relabeled_covered : relabeled.Covered := by
  have ok := ready.covered (fun _ => 0) .nil
  exact ⟨ok.domain,ok.initialized⟩

theorem weak_origin :
    ¬ Nonempty (CFunc.Body.{0} [] bad) ∧
    relabeled_covered.deliver.val = safe.code :=
  ⟨bad_rejected,rfl⟩

theorem guarded : (ready.deliver (fun _ => 0) .nil).val = safe.code := rfl

theorem rejected_control {I : Type u} (env : I → Clight.IntegerBindings) (f : I → Int) :
    ¬ ∃ p : Control bad, Control.Prepared limits p env f := by
  rintro ⟨p, h⟩
  have approved : Control.Prepared limits.forReturn p env f :=
    ⟨h.resources.constantReturn,h.domain,h.defined⟩
  exact bad_rejected ⟨.integer approved⟩

/-- All candidate statements fail for the bare division, even if their
generic execution evidence has the right price and realizable inputs. -/
theorem no_delivery {I : Type u} (ctx : DraftCtx) (env : I → Clight.IntegerBindings)
    (f : I → Int) (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (code : statement) : ¬ Control.Delivery ctx bad env f size extras code := by
  intro h
  obtain ⟨domain,_,p,_,run⟩ := (Control.delivery_iff size extras code).mp h
  exact rejected_control env f ⟨p,cost_only,domain,run⟩

theorem relabeled_rejected :
    ¬ Control.Delivery limits bad (fun _ : Unit => fun _ => none) (fun _ => 0)
      (fun _ => 0) .nil relabeled_covered.deliver.val :=
  no_delivery _ _ _ _ _ _

/-- The guarded computation still delivers this exact statement. -/
theorem guarded_delivery :
    Control.Delivery limits (.binop CLandOp.land (.lit (.intLit .I32 true 0 rfl) rfl) bad)
      (fun _ : Unit => fun _ => none) (fun _ => 0) (fun _ => 0) .nil safe.code :=
  ready.delivery _ _

theorem stored_assignment :
    safeBody.Implements (fun _ => 0) .nil inferInstance safe.code :=
  (safeBody.deliver (fun _ => 0) .nil).property

/-- Returning zero would give the right value. Replacing the stored
short circuit with that literal still fails the exact emission rule. -/
theorem reject_substitute :
    ¬ safeBody.Implements (fun _ => 0) .nil inferInstance (.Sset (tempId 0) (Control.num 0)) := by
  intro h
  cases h.exact

end Tests.ConstructionAudit
