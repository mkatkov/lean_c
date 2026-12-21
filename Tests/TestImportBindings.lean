import LeanC.Contract.Imports
import Tests.TestContractRegistry

/-! The same registry provides a unary byte function and two binary
projections. Replacing the first projection by the second changes the
meaning of a call, even though its prototype and both costs agree. -/
namespace TestImportBindings
open LeanC LeanC.Clight LeanC.Contracts.Scalar TestContractRegistry.Narrowing

abbrev Pair := ScalarDecl.Arguments [byte,byte]

def distinct : Pair
  | ⟨0,_⟩ => ⟨1,by decide⟩
  | ⟨1,_⟩ => ⟨2,by decide⟩

def select (second : Bool) (xs : Pair) : Int :=
  if second then (xs 1).val else (xs 0).val

def projection (second : Bool) : ScalarDecl.Body [byte,byte] byte id (select second) := by
  cases second
  · exact CheckedScalarExpr.parameter (ds := [byte,byte]) (I := Pair) id 0
  · exact CheckedScalarExpr.parameter (ds := [byte,byte]) (I := Pair) id 1

def contract (second : Bool) : Spec [byte,byte] byte where
  requires _ _ := True
  ensures xs _ z _ := z = select second xs
  modifies _ _ _ := False
  history _ := True
  time _ := 2
  memory _ := 2

theorem verifiedPair (second : Bool) :
    CFunc.VerifiedParameters (ds := [byte,byte]) (CExpr.constantLimits [byte.type,byte.type])
      (contract second) (projection second) := by
  letI : Nonempty Pair := ⟨distinct⟩
  apply CFunc.VerifiedParameters.ofPrepared (projection second).prepareReturnConstant
  constructor
  · intro xs _ _
    exact ⟨_,⟨xs,rfl⟩,rfl,rfl⟩
  · exact fun _ _ => trivial
  · rintro _ ⟨_,rfl⟩
    rfl
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · intro n
    cases second <;> exact ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro q h
    cases h

def budget : SourceRequirement := fun t m => ∀ n, t.val n ≤ 2 ∧ m.val n ≤ 2

abbrev base := {registry with requiresCost := budget}
def library := (base.addFunction (verifiedPair false).definition).addFunction (verifiedPair true).definition

theorem checked : library.ScalarRegistry := by
  have start : base.ScalarRegistry := verified.registry budget
    (fun _ => ⟨Nat.le_refl _,Nat.le_succ _⟩)
  have first := start.appendParameters (projection false) (verifiedPair false).prepared
    (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)
  exact first.appendParameters (projection true) (verifiedPair true).prepared
    (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)

def requirements (second : Bool) : Bool → Import
  | false => ⟨[byte],byte,spec⟩
  | true => ⟨[byte,byte],byte,contract second⟩

def slots (second : Bool) : Bool → Nat
  | false => 0
  | true => if second then 2 else 1

private theorem located (second : Bool) :
    programFindFunc library (slots second true) = some (verifiedPair second).definition := by
  cases second <;> rfl

/-- The unary and binary signatures prevent a shared slot, even when
the two declarations agree on result and first argument. -/
theorem separate {p : CProgram.{0}} {s : Bool → Nat} {second : Bool}
    (h : Imports p (requirements second) s) : s false ≠ s true := by
  intro same
  have length : 1 = 2 := congrArg List.length (h.alias false true same).1
  contradiction

theorem bound (second : Bool) : Imports library (requirements second) (slots second) := by
  intro i
  cases i
  · exact verified.publish rfl
  · exact (verifiedPair second).publish (located second)

/-- The pair (1,2) distinguishes the contracts for every implementation
of the two imports. No inspection of the binary function is required. -/
theorem bindings_iff {p : CProgram.{0}} {s : Bool → Nat} {actual : Bool}
    (bound : Imports p (requirements actual) s) (requested : Bool) :
    Imports p (requirements requested) s ↔ actual = requested := by
  constructor
  · intro h
    have left : Published p (s true) (contract actual) := bound true
    have right : Published p (s true) (contract requested) := h true
    obtain ⟨_,x,y⟩ := (left.compatible right distinct).2 trivial
    have same : select actual distinct = select requested distinct := Eq.trans (Eq.symm x) y
    cases actual <;> cases requested <;> first | rfl | contradiction
  · rintro rfl
    exact bound

/-- Both slots pass the existing signature and price check for the
first projection. Only its actual implementation meets the import. -/
theorem wrong_behavior :
    let f := (verifiedPair false).definition
    (∀ actual, callResolves library (slots actual true) f.signature f.declaredTime f.declaredMem) ∧
      Imports library (requirements false) (slots false) ∧
      ¬ Imports library (requirements false) (slots true) := by
  intro f
  refine ⟨fun actual => ⟨_,located actual,?_⟩,bound false,
    fun h => Bool.noConfusion ((bindings_iff (bound true) false).mp h)⟩
  cases actual <;> exact ⟨rfl,rfl,rfl⟩

end TestImportBindings
