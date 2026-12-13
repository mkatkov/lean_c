import Examples.NativeBinary

namespace Examples.NativeLimits
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeVolatile (ctx rules size Ready)
open Examples.NativeArguments (linkedEnv initialized)
open Examples.NativeBinary (calculation lhs rhs ready)
open Examples.NativeResources (observable EventLimit basic)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The resource author supplies a comparison only for clients who
want decidable checks against a requested maximum. -/
instance : Law.Check observable where
  fits a b _ := decide (a.count ≤ b.count)
  sound ok h := Nat.le_trans h (of_decide_eq_true ok)

instance : HistoryLaw basic.evidence observable ⟨0⟩ where
  sound _ _ h := by
    obtain ⟨_,_,_,_,_,_,_,_,_,_,_,⟨⟨silent,_⟩,_⟩,_⟩ := h
    change (events _).length ≤ 0
    rw [silent]
    exact Nat.le_refl _

def extended := basic.withResource observable ⟨0⟩

theorem unchanged : extended.code = basic.code ∧ extended.bounds = basic.bounds ∧
    extended.fitsAt 64 ⟨fun _ => 1⟩ ⟨⟨fun _ => 0⟩,⟨fun _ => 0⟩⟩ (ctx 0).store = true :=
  ⟨rfl,rfl,rfl⟩

def within (op : RingOp) (steps bytes cap : Nat) :=
  (calculation op).fitsAt 32 ⟨fun _ => steps⟩ ⟨⟨fun _ => bytes⟩,⟨fun _ => 0⟩⟩ (ctx cap).store

/-- Characterize acceptance for all limits, including those too small.
Failure means the derived bound does not fit the request. -/
theorem within_iff (op : RingOp) (steps bytes cap : Nat) :
    within op steps bytes cap = true ↔ 55 ≤ steps ∧ 3 ≤ bytes ∧ 9 ≤ cap := by
  change (decide (55 ≤ steps) && (decide (3 ≤ bytes ∧ 0 ≤ (0 : Nat)) &&
    (decide (9 ≤ cap) && true))) = true ↔ _
  simp

def domain : Entry Unit :=
  fun _ _ g e _ m => g = linkedEnv ∧ e = empty_env ∧ Ready linkedEnv empty_env m

theorem inhabited (i : Unit) : ∃ xi g e le m, domain i xi g e le m := by
  obtain ⟨m,_,start⟩ := initialized
  exact ⟨Main.noProviders,linkedEnv,empty_env,create_undef_temps [],m,rfl,rfl,start⟩

theorem covers (op : RingOp) : ∀ i xi g e le m, domain i xi g e le m →
    (BinaryInteger.operands lhs rhs).Ready i xi g e le m ∧
      (BinaryInteger.ring (k := .u32) op rfl).Defined lhs rhs i le m := by
  rintro _ xi g e le m ⟨rfl,rfl,start⟩
  refine ⟨ready start xi le,?_⟩
  intro _ _ _ _ _ _ _ _ _ _
  exact ⟨_,rfl⟩

/-- Three samples, a two-argument call, conversions and one arithmetic
operation. Each sample costs eleven. Both outer operands include casts.
These limits are independent of the Clight transition count. -/
theorem source_iff (op : RingOp) (work cells : Nat) :
    (calculation op).fitsSourceAt 32 ⟨fun _ => work⟩ ⟨fun _ => cells⟩ = true ↔
      45 ≤ work ∧ 2 ≤ cells := by
  cases op <;> change decide (45 ≤ work ∧ 2 ≤ cells) = true ↔ _ <;> simp

def deliver (op : RingOp) := (calculation op).deliverWithin domain
    ⟨fun _ => 55⟩ ⟨⟨fun _ => 3⟩,⟨fun _ => 0⟩⟩ (ctx 9).store inhabited (covers op)
    (fun _ => (within_iff op 55 3 9).mpr (by decide))
    ⟨fun _ => 45⟩ ⟨fun _ => 2⟩ (fun _ => (source_iff op 45 2).mpr (by decide))

theorem delivered_usage (op : RingOp) :
    ((calculation op).usage 32).Fits 45 2 :=
  (deliver op).property.sourceFits ()

theorem exact_code (op : RingOp) : (deliver op).val = (calculation op).code :=
  (deliver op).property.exactCode

end Examples.NativeLimits
