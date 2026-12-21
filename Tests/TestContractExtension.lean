import Tests.TestContractCore

/-! Can the existing process fold discharge an extension comparing two
runs? For straight-line copies, the return depends on a single entry cell.
This checks only the returned integer, with no claim about side channels. -/
namespace TestContractExtension
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Static TestContractCore

abbrev Cell (lit : CheckedStaticLiteral) := Fin lit.source.count

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int}

/-- Two runs agreeing on the designated cells must return the same integer. -/
def determinedBy (visible : Cell lit → Prop) : Clause lit :=
  fun runs => ∀ x y, runs x → runs y →
    (∀ j, visible j → x.initial j = y.initial j) → x.result = y.result

/-- Trace an output cell back through the second process and then the first. -/
def origin (p : SequentialProcess (Write lit) update) : Cell lit → Cell lit :=
  p.fold (R := Cell lit → Cell lit)
    (fun {f} w => match f, w with
      | _, .copy src dst => fun j => if j = dst then src else j)
    (fun left right j => left (right j))

theorem origin_correct (p : SequentialProcess (Write lit) update) (s : Contents lit)
    (j : Cell lit) : update s j = s (origin p j) := by
  induction p generalizing s j with
  | one w =>
    cases w with
    | copy src dst =>
      change (if j = dst then s src else s j) = s (if j = dst then src else j)
      split <;> rfl
  | seq _ _ left right => exact (right _ _).trans (left _ _)

def dependency (b : Returning lit update observe) : Cell lit :=
  match observe, b.result with
  | _, .cell j => origin b.action j

theorem result_eq (b : Returning lit update observe) (s : Contents lit) :
    (run b s).result = convertInt .s32 (s (dependency b)) := by
  obtain ⟨p,r⟩ := b
  cases r with
  | cell j => exact congrArg (convertInt .s32) (origin_correct p s j)

theorem sufficient (b : Returning lit update observe) (pre : Contents lit → Prop)
    (visible : Cell lit → Prop) (ok : visible (dependency b)) :
    determinedBy visible (behavior b pre) := by
  rintro _ _ ⟨s,_,rfl⟩ ⟨t,_,rfl⟩ same
  rw [result_eq, result_eq]
  exact congrArg _ (same _ ok)

/-- With all valid tables admitted, changing just the dependency from
zero to one witnesses failure. A restricted precondition could hide it. -/
theorem exact_iff (b : Returning lit update observe) (visible : Cell lit → Prop) :
    determinedBy visible (behavior b (Valid lit)) ↔ visible (dependency b) := by
  refine ⟨?_,sufficient b _ visible⟩
  intro h
  apply Classical.byContradiction
  intro hidden
  let s : Contents lit := fun _ => 0
  let t : Contents lit := fun j => if j = dependency b then 1 else 0
  have fits (k : IntKind) : InRange k 0 ∧ InRange k 1 := by cases k <;> decide
  have vs : Valid lit s := fun _ => (fits _).1
  have vt : Valid lit t := by
    intro j
    unfold t
    split
    · exact (fits _).2
    · exact (fits _).1
  have same : ∀ j, visible j → s j = t j := by
    intro j ok
    exact (ite_eq_right (show j ≠ dependency b from fun e => hidden (e ▸ ok))).symm
  have eq := h _ _ ⟨s,vs,rfl⟩ ⟨t,vt,rfl⟩ same
  rw [result_eq,result_eq] at eq
  simp only [s,t,ite_eq_left rfl] at eq
  exact (by decide : convertInt .s32 0 ≠ convertInt .s32 1) eq

theorem admission_iff (ctx : DraftCtx) (c : Contract lit) (all : c.requires = Valid lit)
    (b : Returning lit update observe) (visible : Cell lit → Prop) :
    Satisfies ctx (c.extend (determinedBy visible)) b ↔
      Satisfies ctx c b ∧ visible (dependency b) := by
  rw [extend_iff,all,exact_iff]

/-- Add the derived guarantee to any existing contract, keeping its
precondition, context, earlier clauses and registered definition. -/
def strengthen {ctx : DraftCtx} {c : Contract lit} (f : TestContractCore.Function ctx c)
    (visible : Cell lit → Prop) (ok : visible (dependency f.body)) :
    TestContractCore.Function ctx (c.extend (determinedBy visible)) :=
  {f with valid := (extend_iff _ _ _ _).mpr ⟨f.valid,sufficient _ _ _ ok⟩}

theorem same_definition {ctx : DraftCtx} {c : Contract lit}
    (f : TestContractCore.Function ctx c) (visible : Cell lit → Prop)
    (ok : visible (dependency f.body)) :
    (strengthen f visible ok).definition = f.definition := rfl

section
open Examples.CopyIndex TestContractCore.Example

/-- Both writes compose. The original middle cell is overwritten before
it is read, so the return depends on the first cell alone. -/
theorem writer_iff (visible : Cell Examples.CopyIndex.lit → Prop) :
    Satisfies (constantContext []) (spec.extend (determinedBy visible)) twice ↔
      visible src := by
  rw [admission_iff _ _ rfl]
  exact ⟨fun h => h.2,fun h => ⟨writer.valid,h⟩⟩

theorem rejects_middle :
    ¬ Satisfies (constantContext []) (spec.extend (determinedBy (· = middle))) twice :=
  fun h => (by decide : src ≠ middle) ((writer_iff _).mp h)
end
end TestContractExtension
