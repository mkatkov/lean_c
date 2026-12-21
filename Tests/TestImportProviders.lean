import Tests.TestMultiImport

/-! Two independently verified implementations of the byte identity
contract. Both providers require the combined program to fit its cap. -/
namespace TestImportProviders
open LeanC LeanC.Clight LeanC.Contracts.Scalar TestContractRegistry.Narrowing
open TestMultiImport (identitySpec requirements)

def limits (bound : Nat) : SourceRequirement :=
  fun t m => ∀ n, t.val n ≤ bound ∧ m.val n ≤ 1

def provider (cast : Bool) (bound : Nat) : CProgram.{0} :=
  { (if cast then TestLibraryContract.other else registry) with requiresCost := limits bound }

theorem registered (cast : Bool) {bound : Nat} (fits : 3 ≤ bound) :
    (provider cast bound).ScalarRegistry := by
  cases cast
  · exact verified.registry (limits bound) (fun _ =>
      ⟨Nat.le_trans (by decide : 2 ≤ 3) fits,Nat.le_refl _⟩)
  · exact TestLibraryContract.checked.registry (limits bound) (fun _ => ⟨fits,Nat.le_refl _⟩)

/-- The identity postcondition is stronger than the nonzero post used
in the single-call test. Derive it on each implementation's actual runs. -/
theorem published (cast : Bool) (bound : Nat) :
    Published (provider cast bound) 0 identitySpec := by
  cases cast
  · have h := (lookup_iff (b := body) (ready := admitted) rfl).mp TestLibraryContract.first
    apply (lookup_iff (b := body) (ready := admitted) rfl).mpr
    refine {h with ensures := ?_}
    rintro _ ⟨_,rfl⟩
    rfl
  · have h := (lookup_iff (b := TestLibraryContract.alternative)
      (ready := TestLibraryContract.checked.prepared) rfl).mp TestLibraryContract.second
    apply (lookup_iff (b := TestLibraryContract.alternative)
      (ready := TestLibraryContract.checked.prepared) rfl).mpr
    refine {h with ensures := ?_}
    rintro _ ⟨i,rfl⟩
    exact IntegerModel.convert_preserves (i.val 0).property

abbrev providers (a b : Bool) (bound : Nat) :=
  (provider a bound).appendLibrary (provider b bound)

def position (i : Bool) : Nat := if i then 1 else 0

theorem bindings (a b : Bool) (bound : Nat) :
    Imports (providers a b bound) requirements position := by
  have one (x : Bool) : Imports (provider x bound) requirements (fun _ => 0) :=
    fun _ => published x bound
  intro i
  cases i
  · exact (one a).append (provider b bound) false
  · have shifted := (one b).prepend (provider a bound) true
    cases a <;> exact shifted

theorem checked (a b : Bool) {bound : Nat} (fits : 3 ≤ bound) :
    (providers a b bound).ScalarRegistry := by
  have host := registered a fits
  have lib := registered b fits
  apply (host.appendLibrary_iff lib).mpr
  have budget : limits bound
      ⟨fun n => max (programWorstTime (provider a bound) n) (programWorstTime (provider b bound) n)⟩
      ⟨fun n => max (programWorstMem (provider a bound) n) (programWorstMem (provider b bound) n)⟩ :=
    fun n => ⟨Nat.max_le.mpr ⟨(host.spec.cost n).1,(lib.spec.cost n).1⟩,
      Nat.max_le.mpr ⟨(host.spec.cost n).2,(lib.spec.cost n).2⟩⟩
  refine ⟨?_,budget,budget⟩
  cases b <;> intro s member <;> cases member

theorem accepts (a b : Bool) {bound : Nat} (fits : 3 ≤ bound)
    (t : StepCost) (m : CellCost) (cost : limits bound t m) :
    let p := providers a b bound
    p.requiresCost ⟨fun n => max (programWorstTime p n) (t.val n)⟩
      ⟨fun n => max (programWorstMem p n) (m.val n)⟩ := by
  intro p
  have prior := (checked a b fits).spec.cost.1
  have budget : limits bound ⟨fun n => max (programWorstTime p n) (t.val n)⟩
      ⟨fun n => max (programWorstMem p n) (m.val n)⟩ :=
    fun n => ⟨Nat.max_le.mpr ⟨(prior n).1,(cost n).1⟩,Nat.max_le.mpr ⟨(prior n).2,(cost n).2⟩⟩
  exact ⟨budget,budget⟩

/-- The earlier nonzero contract admits a constant return. An identity
client would be unsound if it accepted the weaker guarantee. -/
private def alwaysTwo : ScalarDecl.Body [byte] byte
    (fun i : Subtype positive => i.val) (fun _ => (2 : Int)) :=
  (CheckedInteger.literal .u8 2).inFrame (ds := [byte]) (fun i : Subtype positive => i.val)

theorem weak_contract :
    ∃ p : CProgram.{0}, p.ScalarRegistry ∧ Published p 0 TestLibraryContract.promise ∧
      ¬ Published p 0 identitySpec := by
  letI : Nonempty (Subtype positive) := ⟨two⟩
  have h : CFunc.VerifiedParameters (ds := [byte]) (CExpr.constantLimits [byte.type])
      TestLibraryContract.promise alwaysTwo := by
    apply CFunc.VerifiedParameters.ofPrepared alwaysTwo.prepareReturnConstant
    constructor
    · intro xs _ ok
      exact ⟨_,⟨⟨xs,ok⟩,rfl⟩,rfl,rfl⟩
    · rintro _ ⟨i,rfl⟩
      exact i.property
    · rintro _ ⟨_,rfl⟩
      exact (by decide : (2 : Int) ≠ 0)
    · exact fun _ _ _ impossible => impossible.elim
    · exact fun _ _ => trivial
    · exact fun _ => ⟨(by decide : 1 ≤ 3),Nat.le_refl 1⟩
    · intro q member
      obtain rfl := List.mem_singleton.mp member
      rintro _ _ ⟨_,rfl⟩ ⟨_,rfl⟩ _
      rfl
  refine ⟨_,h.registry (limits 3) (fun _ => ⟨(by decide : 1 ≤ 3),Nat.le_refl 1⟩),h.publish rfl,?_⟩
  intro claim
  have meets := (lookup_iff (b := alwaysTwo) (ready := h.prepared) rfl).mp claim
  let one : Subtype positive := ⟨tuple 1 (by decide), by change (1 : Int) ≠ 0; decide⟩
  have impossible : (2 : Int) = 1 := meets.ensures _ ⟨one,rfl⟩
  contradiction

end TestImportProviders
