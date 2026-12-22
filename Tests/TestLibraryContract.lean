import LeanC.Library
import Tests.TestContractRegistry

/-! A client proof depends on the published scalar contract. Two bodies
have different work costs. The common bound accounts for both. -/
namespace TestLibraryContract
open LeanC LeanC.Clight LeanC.CExpr.ComputesScalar LeanC.Contracts LeanC.Contracts.Scalar
open TestContractRegistry.Narrowing

/-- This shared contract allows the extra cast and requires determinism.
The original test's stronger existential clause about returning two fails
on a call restricted to one, as `Narrowing.selected` shows. -/
def promise : Spec [byte] byte :=
  {spec with time := fun _ => 3, extensions := [deterministic]}

theorem first : Published registry 0 promise := by
  apply (lookup_iff (p := registry) (slot := 0) (b := body) (ready := admitted) rfl).mpr
  refine {verified.checked.toHolds with bounds := ?_,extensions := ?_}
  · exact fun _ => ⟨Nat.le_succ 2,Nat.le_refl _⟩
  intro q h
  obtain rfl := List.mem_singleton.mp h
  exact verified.checked.extensions _ (.head _)

def alternative := body.intCast .u8

theorem checked :
    CFunc.VerifiedParameters (ds := [byte]) (CExpr.constantLimits [byte.type]) promise alternative := by
  letI : Nonempty (Subtype positive) := ⟨two⟩
  apply CFunc.VerifiedParameters.ofPrepared alternative.prepareReturnConstant
  have same : (fun i : Subtype positive => IntegerModel.convertInt .u8 (i.val 0).val) =
      (fun i : Subtype positive => (i.val 0).val) :=
    funext fun i => IntegerModel.convert_preserves (i.val 0).property
  have h := (lookup_iff (b := body) (ready := admitted) rfl).mp first
  change Holds promise _ (graph (fun i : Subtype positive => i.val)
    (fun i => IntegerModel.convertInt .u8 (i.val 0).val)) _ _
  rw [same]
  exact {h with bounds := fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩}

def other : CProgram.{0} := {registry with mods := [⟨[checked.definition],[]⟩]}

theorem second : Published other 0 promise := checked.publish rfl

theorem charges :
    verified.definition.declaredTime 0 = 2 ∧ checked.definition.declaredTime 0 = 3 :=
  ⟨rfl,rfl⟩

/-- An installation requiring the original two-unit work limit must
reject the alternative even if it keeps the same value guarantees. -/
theorem tight :
    ¬ Published other 0 {promise with time := fun _ => 2} := by
  intro pub
  have h := (lookup_iff (b := alternative) (ready := checked.prepared) rfl).mp pub
  exact (by decide : ¬ 3 ≤ 2) (h.bounds 0).1

/-- The enclosing budget includes one unit for the caller's return. -/
abbrev context (p : CProgram.{0}) :=
  (ScopedDraft.empty ((programFuncs p).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ 6 ∧ m.val n ≤ 1)

def operands (p : CProgram.{0}) (v : Int) (fits : IntegerModel.InRange .s32 v) :
    (j : Fin [byte].length) → ScalarActual (context p) Unit ([byte].get j)
  | ⟨0,_⟩ => (convert .u8 (.pure (.literal .s32 v fits))).argument

def Accepted (p : CProgram.{0}) (slot : Nat) (v : Int) (fits : IntegerModel.InRange .s32 v) :=
  let args := operands p v fits
  ∃ (J : Type) (vs : J → Tuple) (y : J → byte.Value)
    (limits : ScopedDraft [byte.type]) (b : ScalarDecl.Body [byte] byte vs y)
    (ready : b.Prepared limits.forReturn)
    (found : programFindFunc p slot = some (.withParameters b ready))
    (pick : Unit → J) (actual : ∀ i, vs (pick i) = scalarOperands (ds := [byte]) args i),
    CExpr.VerifiedCall (p := p) promise args found pick actual (fun _ => 5) (fun _ => 1) ∧
    y (pick ()) ≠ (0 : Int)

/-- The only evidence about the library comes from the published
contract at its position. No body or conversion witness is an input. -/
theorem client {p : CProgram.{0}} {slot : Nat} (pub : Published p slot promise)
    (v : Int) (fits : IntegerModel.InRange .s32 v) :
    Accepted p slot v fits ↔ IntegerModel.convertInt .u8 v ≠ 0 := by
  rw [← IntegerModel.convert_preserves (IntegerModel.convert_range .u8 v)]
  constructor
  · rintro ⟨J,vs,y,limits,b,ready,found,pick,actual,_⟩
    have valid := (converted_iff (operands p v fits) found pub).mp ⟨pick,actual⟩ ()
    exact valid
  · intro valid
    obtain ⟨J,vs,y,limits,b,ready,found,pick,actual,h⟩ :=
      pub.importCall (operands p v fits) (fun _ => valid)
        (by intro q h; obtain rfl := List.mem_singleton.mp h; exact stable)
        (fun | ⟨0,_⟩ => trivial) (fun | ⟨0,_⟩ => trivial)
        (fun _ _ bound => ⟨trivial,fun n =>
          ⟨Nat.le_trans (bound n).1 (Nat.le_succ 5),(bound n).2⟩⟩)
        (by intro f found sign; exact ⟨by intro n; cases f <;> trivial, trivial⟩)
    exact ⟨_,_,_,_,_,_,found,pick,actual,h,h.checked.ensures _ ⟨(),rfl⟩⟩

theorem replacements :
    Accepted registry 0 257 (by decide) ∧ Accepted other 0 257 (by decide) ∧
    ¬ Accepted registry 0 256 (by decide) ∧ ¬ Accepted other 0 256 (by decide) := by
  rw [client first,client second,client first,client second]
  decide

/-- A prepended host and an appended second library leave the verified
call available at its new slot. This is an operand judgment, independent
of whole-program admission. -/
theorem shifted {p : CProgram.{0}} {slot : Nat} (pub : Published p slot promise)
    (host tail : CProgram.{0}) :
    let joined := (host.appendLibrary p).appendLibrary tail
    Accepted joined ((programFuncs host).length + slot) 257 (by decide) := by
  have moved := (Published.transport (host.library_lookup p slot)).mpr pub
  obtain ⟨_,_,_,_,_,_,found,meets⟩ := moved
  exact (client ((lookup_iff (CProgram.host_lookup tail found)).mpr meets) _ _).mpr (by decide)

/-- Both definitions have the same type. The new caller invokes the
second slot and pays for the return in its enclosing context. -/
theorem installed :
    let p := registry.appendLibrary other
    p.ScalarRegistry ∧ ∃ f, (p.addEntry f).ScalarRegistry ∧
      f.calls.map CallSite.slot = [1] ∧ ∀ n, f.declaredTime n ≤ 6 ∧ f.declaredMem n ≤ 1 := by
  intro p
  have host : registry.ScalarRegistry := verified.registry (fun _ _ => True) trivial
  have lib : other.ScalarRegistry := checked.registry (fun _ _ => True) trivial
  have reg : p.ScalarRegistry :=
    (host.appendLibrary_iff lib).mpr ⟨(by intro s h; cases h),trivial,trivial⟩
  have pub : Published p 1 promise :=
    (Published.transport (registry.library_lookup other 0)).mpr second
  obtain ⟨_,_,_,_,b,ready,found,pick,actual,h,_⟩ := (client pub 257 (by decide)).mpr (by decide)
  let call := applyParametersAt (p := p) 1 b ready (operands p 257 (by decide)) pick actual found
  have bound (n : Nat) : CFunc.returnWork call.expression n ≤ 6 ∧
      exprMemFn call.expression n ≤ 1 :=
    ⟨Nat.succ_le_succ (h.checked.bounds n).1,(h.checked.bounds n).2⟩
  have paid : call.Prepared := ⟨h.domain,.ofAdmission ((((context p).forActivation 0).admits_iff _).mpr
    ⟨⟨h.checked.accepted,trivial,bound⟩,h.checked.additional,trivial⟩),h.accounted⟩
  exact ⟨reg,_,reg.appendComputed call paid h.linked ⟨trivial,trivial⟩,rfl,bound⟩

end TestLibraryContract
