import LeanC.Native.Coverage
import Examples.SourceScalar

/-! The source expression, its intended bits and its budget all constrain
the actual assignment. These checks quantify over candidate derivations. -/
namespace TestScalarIdentity
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource
open Examples.NativeControl.Wide Examples.NativeScalar
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private def size (_ : Input) := 64
private def assignment := (too_small.1.covered size .nil).deliver.val

/-- The delivered mixed calculation allows exactly the intended return bits
for the full U64 domain, even if a different source derivation is offered. -/
theorem mixed_claim_iff (claim : Input → BitVec BinaryFloatFormat.binary64.width) :
    (∃ (a : CheckedScalarExpr Scope bindings (.floating .binary64)
          (fun n => .bitPattern (claim n).toNat) .x86_64) (h : a.Prepared (limits 11 0)),
        a.term.expr = checked.term.expr ∧ assignment = (h.covered size .nil).deliver.val) ↔
      claim = expected := by
  constructor
  · intro delivered
    have fixed := (scalar_expr_delivery_iff (d := .floating .binary64)
      (limits 11 0) checked.term.expr bindings (fun n => .bitPattern (claim n).toNat)
      assignment size .nil).mpr delivered
    obtain ⟨_,code,same,_,behavior⟩ := scalar_expr_delivery_behavior fixed size .nil
    change statement.Sset (tempId 1) too_small.1.lower = statement.Sset (tempId 1) code at same
    cases same
    funext i
    obtain ⟨init,v,⟨bits,rep,read⟩,run⟩ := behavior i
    obtain ⟨_,_,w,⟨wanted,orig,seen⟩,actual⟩ := too_small.1.implements i
    let g := globalenv ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩
    let fn := Main.functionOf [] .Sskip
    have hv := (run init Main.noProviders g fn .Kstop empty_env Mem.empty).1
    have hw := (actual init g empty_env Mem.empty Main.noProviders fn .Kstop (size i)).1
    have eq : w = v := (hv w).mp ((hw w).mpr rfl)
    subst w
    cases Option.some.inj (read.symm.trans seen)
    exact BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp (Eq.trans rep (Eq.symm orig)))
  · rintro rfl
    exact ⟨checked,too_small.1,rfl,rfl⟩

/-- No alternative checked derivation of this source can meet a cap of ten. -/
theorem tight_budget :
    ¬ ∃ (a : CheckedScalarExpr Scope bindings (.floating .binary64)
          (fun n => .bitPattern (expected n).toNat) .x86_64) (h : a.Prepared (limits 10 0)),
      a.term.expr = checked.term.expr ∧ assignment = (h.covered size .nil).deliver.val := by
  rintro ⟨a,h,same,_⟩
  have proof := h.resources
  rw [same] at proof
  exact (by decide : ¬ 11 ≤ 10) (proof.accepted.2 0).1

end TestScalarIdentity
