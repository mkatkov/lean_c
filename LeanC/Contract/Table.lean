import LeanC.Contract
import LeanC.Program

/-! A straight-line function on a single writable table. Its history
observes destinations in execution order, including repeated writes. -/
namespace LeanC
open Clight Native.Static Contracts

namespace Contracts.Table

abbrev Cell (lit : CheckedStaticLiteral) := Fin lit.source.count
abbrev TableRun (lit : CheckedStaticLiteral) := Run Unit Int (Contents lit) (List (Cell lit))
abbrev TableContract (lit : CheckedStaticLiteral) :=
  Contract Unit Int (Contents lit) (Cell lit) (List (Cell lit))

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int}

/-- Observe every write, including an assignment of the old value. -/
def destinations (p : SequentialProcess (Write lit) update) : List (Fin lit.source.count) :=
  p.fold (fun {f} w => match f, w with
    | _, .copy _ dst => [dst]) List.append

def runs (b : Returning lit update observe) (pre : Contents lit → Prop) :
    Behavior Unit Int (Contents lit) (List (Cell lit)) :=
  fun r => ∃ s, pre s ∧ ⟨(),s,(b.run s).2,(b.run s).1,destinations b.action⟩ = r

def writes {n : Nat} (h : List (Fin n)) (j : Fin n) : Prop := j ∈ h

/-- Every untouched cell survives composition, including overlapping copies. -/
theorem untouched (p : SequentialProcess (Write lit) update) (s : Contents lit)
    (j : Fin lit.source.count) (away : j ∉ destinations p) : update s j = s j := by
  induction p generalizing s with
  | one a =>
    cases a with
    | copy src dst =>
      have ne : j ≠ dst := fun eq => away (eq ▸ List.mem_singleton.mpr rfl)
      exact ite_eq_right ne
  | seq a b left right =>
    change j ∉ destinations a ++ destinations b at away
    exact (right _ (fun h => away (List.mem_append_right _ h))).trans
      (left _ (fun h => away (List.mem_append_left _ h)))

end Contracts.Table

open Contracts.Table
variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int}

/-- All observations and charges are derived from the returning sequence.
The context also checks any resource models installed with limiting. -/
structure CFunc.VerifiedSteps (ctx : DraftCtx) (c : TableContract lit)
    (b : Returning lit update observe) : Prop where
  admitted : Admitted b ctx.requiresCost
  domain : ∃ s, c.requires () s
  valid : ∀ s, c.requires () s → Valid lit s
  checked : CContext.Satisfies ctx c writes (runs b (c.requires ()))
    (b.time Write.assignment Observe.expression) (b.cells Write.assignment Observe.expression)
    ((CFunc.withSteps.{0} b admitted).sourceCharges.get rfl 0)

namespace CFunc.VerifiedSteps

variable {ctx : DraftCtx} {c : TableContract lit} {b : Returning lit update observe}

def definition (h : VerifiedSteps ctx c b) : CFunc.{0} := .withSteps b h.admitted

theorem executable (h : VerifiedSteps ctx c b) : h.definition.Executable := .steps

theorem frame (h : VerifiedSteps ctx c b) (s : Contents lit) (hs : c.requires () s)
    (j : Cell lit) (away : ¬ c.modifies () s j) : (b.run s).1 j = s j :=
  untouched b.action s j fun mem => away (h.checked.modifies _ ⟨s,hs,rfl⟩ j mem)

theorem extend_iff {q : Clause Unit Int (Contents lit) (List (Cell lit))} :
    VerifiedSteps ctx (c.extend q) b ↔ VerifiedSteps ctx c b ∧ q (runs b (c.requires ())) := by
  constructor
  · intro h
    obtain ⟨base,extra⟩ := CContext.satisfies_extend_iff.mp h.checked
    exact ⟨⟨h.admitted,h.domain,h.valid,base⟩,extra⟩
  · rintro ⟨h,extra⟩
    exact ⟨h.admitted,h.domain,h.valid,CContext.satisfies_extend_iff.mpr ⟨h.checked,extra⟩⟩

def Published (p : CProgram.{0}) (slot : Nat) (ctx : DraftCtx) (c : TableContract lit) : Prop :=
  ∃ u o, ∃ (body : Returning lit u o) (h : VerifiedSteps ctx c body),
    programFindFunc p slot = some h.definition

theorem published_iff {p : CProgram.{0}} {slot : Nat} {ready : Admitted b ctx.requiresCost}
    (found : programFindFunc p slot = some (.withSteps b ready)) :
    Published p slot ctx c ↔ VerifiedSteps ctx c b := by
  constructor
  · rintro ⟨_,_,body,h,atSlot⟩
    have eq := programFindFunc_unique atSlot found
    change CFunc.withSteps body h.admitted = CFunc.withSteps b ready at eq
    cases eq
    exact h
  · exact fun h => ⟨_,_,b,h,found⟩

end CFunc.VerifiedSteps
end LeanC
