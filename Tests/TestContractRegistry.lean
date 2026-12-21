import LeanC.Contract.Scalar

namespace TestContractRegistry
open LeanC LeanC.Clight LeanC.CExpr.ComputesScalar LeanC.Contracts LeanC.Contracts.Scalar

namespace Narrowing

abbrev byte := ScalarDecl.integer (.fixed .u8)
abbrev Tuple := ScalarDecl.Arguments [byte]

def positive (xs : Tuple) := (xs 0).val ≠ 0

def tuple (v : Int) (ok : IntegerModel.InRange .u8 v) : Tuple
  | ⟨0,_⟩ => ⟨v,ok⟩

def two : Subtype positive := ⟨tuple 2 (by decide),by change (2 : Int) ≠ 0; decide⟩

def body := CheckedScalarExpr.parameter (ds := [byte])
  (fun xs : Subtype positive => xs.val) 0

theorem admitted : body.Prepared (CExpr.constantLimits [byte.type]).forReturn := by
  letI : Nonempty (Subtype positive) := ⟨two⟩
  exact body.prepareReturnConstant

def deterministic : Clause Tuple byte.Value Unit Unit :=
  fun runs => ∀ a b, runs a → runs b → a.input = b.input → a.result = b.result

theorem stable : Hereditary deterministic :=
  fun _ _ sub h a b x y => h a b (sub a x) (sub b y)

def returnsTwo : Clause Tuple byte.Value Unit Unit :=
  fun runs => ∃ a, runs a ∧ a.result = (2 : Int)

def spec : Spec [byte] byte where
  requires xs _ := positive xs
  ensures _ _ z _ := z ≠ (0 : Int)
  modifies _ _ _ := False
  history _ := True
  time _ := 2
  memory _ := 1
  extensions := [deterministic,returnsTwo]

theorem verified :
    CFunc.VerifiedParameters (ds := [byte]) (CExpr.constantLimits [byte.type]) spec body := by
  apply CFunc.VerifiedParameters.ofPrepared admitted
  constructor
  · intro i _ hi
    exact ⟨_,⟨⟨i,hi⟩,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨j,rfl⟩
    exact j.property
  · rintro _ ⟨j,rfl⟩
    exact j.property
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro q hq
    rcases List.mem_cons.mp hq with rfl | hq
    · rintro _ _ ⟨a,rfl⟩ ⟨b,rfl⟩ same
      exact congrArg (fun t : Tuple => (t 0).val) same
    · obtain rfl := List.mem_singleton.mp hq
      exact ⟨_,⟨two,rfl⟩,rfl⟩

def registry : CProgram.{0} :=
  { mods := [⟨[verified.definition],[]⟩], main := 0, pool := [] }

theorem published : Published registry 0 spec := verified.publish rfl

abbrev scope := ScopedDraft.empty ((programFuncs registry).map CFunc.signature)

def narrowedIn (ctx : ScopedDraft ((programFuncs registry).map CFunc.signature))
    (v : Int) (fits : IntegerModel.InRange .s32 v) :
    (j : Fin [byte].length) → ScalarActual ctx Unit ([byte].get j)
  | ⟨0,_⟩ => (convert .u8 (.pure (.literal .s32 v fits))).argument

abbrev narrowed := narrowedIn scope

theorem denied : ¬ ∃ pick : Unit → Subtype positive,
    ∀ i, (pick i).val = scalarOperands (ds := [byte]) (narrowed 256 (by decide)) i := by
  intro h
  exact (converted_iff (b := body) (ready := admitted) (narrowed 256 (by decide))
    rfl published).mp h () rfl

/-- A call with 257 selects only the tuple containing 1. The registered
identity function can return 2 on another input, while this call cannot. -/
theorem selected :
    let args := narrowed 257 (by decide)
    let pick := fun i : Unit => (⟨scalarOperands (ds := [byte]) args i,
      by change (1 : Int) ≠ 0; decide⟩ : Subtype positive)
    let call := applyParametersAt (p := registry) 0 body admitted args pick
    let runs := graph (scalarOperands (ds := [byte]) args) call.result
    call.Linked registry ∧ call.Prepared ∧ call.result () ≠ (0 : Int) ∧
      deterministic runs ∧ ¬ returnsTwo runs := by
  intro args pick call runs
  have h := invoke (b := body) (ready := admitted) args rfl published
    (fun | ⟨0,_⟩ => True.intro) pick (fun _ => rfl)
  have paid : call.Prepared := call.prepare
  refine ⟨h.1,paid,((h.2 paid).1 ()).1,(h.2 paid).2 _ (.head _) stable,?_⟩
  rintro ⟨_,⟨i,rfl⟩,wrong⟩
  exact (by decide : (1 : Int) ≠ 2) wrong

end Narrowing
end TestContractRegistry
