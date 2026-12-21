import LeanC.Contract
import Tests.TestContractCore

/-! Does the common contract keep every obligation of the table prototype?
The equivalence covers arbitrary extensions on the original behavior. -/
namespace TestUnifiedTable
open LeanC LeanC.Clight LeanC.Native.Static LeanC.Contracts
open TestContractCore (destinations)

export LeanC.Contracts.Table (Cell TableRun TableContract runs writes)

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int}

def encode (r : TestContractCore.Execution lit) : TableRun lit :=
  ⟨(),r.initial,r.result,r.final,r.writes⟩

def liftClause (q : TestContractCore.Clause lit) :
    Clause Unit Int (Contents lit) (List (Cell lit)) :=
  fun behavior => q (fun r => behavior (encode r))

def lift (c : TestContractCore.Contract lit) : TableContract lit where
  requires _ := c.requires
  ensures _ := c.ensures
  modifies _ := c.modifies
  history r := c.history ⟨r.initial,r.final,r.result,r.history⟩
  time := c.time
  memory := c.memory
  extensions := c.extensions.map liftClause

theorem behavior_eq (b : Returning lit update observe) (pre : Contents lit → Prop) :
    (fun r => runs b pre (encode r)) = TestContractCore.behavior b pre := by
  funext r
  apply propext
  constructor
  · rintro ⟨s,h,eq⟩
    exact ⟨s,h,congrArg (fun x : TableRun lit =>
      (⟨x.initial,x.final,x.result,x.history⟩ : TestContractCore.Execution lit)) eq⟩
  · rintro ⟨s,h,rfl⟩
    exact ⟨s,h,rfl⟩

/-- Keep admission, source costs, non-vacuity and valid entries explicit.
Satisfaction alone cannot make a raw term executable. -/
theorem table_iff (ctx : DraftCtx) (c : TestContractCore.Contract lit)
    (b : Returning lit update observe) :
    TestContractCore.Satisfies ctx c b ↔
    CFunc.VerifiedSteps ctx (lift c) b := by
  constructor
  · intro h
    refine ⟨h.admitted,h.domain,h.valid,
      ⟨⟨?_,?_,?_,?_,?_,h.bounds,?_⟩,h.admitted.accepted,h.resources⟩⟩
    · exact fun _ s hs => ⟨_,⟨s,hs,rfl⟩,rfl,rfl⟩
    · rintro _ ⟨s,hs,rfl⟩; exact hs
    · rintro _ ⟨s,hs,rfl⟩; exact h.ensures s hs
    · rintro _ ⟨s,hs,rfl⟩; exact h.modifies s hs
    · rintro _ ⟨s,hs,rfl⟩; exact h.history s hs
    · intro q mem
      obtain ⟨p,hp,rfl⟩ := List.mem_map.mp mem
      unfold liftClause
      rw [behavior_eq]
      exact h.extensions p hp
  · rintro ⟨a,domain,valid,h⟩
    refine ⟨a,h.additional,domain,valid,fun s hs => h.ensures _ ⟨s,hs,rfl⟩,
      fun s hs => h.modifies _ ⟨s,hs,rfl⟩,fun s hs => h.history _ ⟨s,hs,rfl⟩,h.bounds,?_⟩
    intro q hq
    rw [← behavior_eq]
    exact h.extensions (liftClause q) (List.mem_map.mpr ⟨_,hq,rfl⟩)

end TestUnifiedTable
