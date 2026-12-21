import LeanC.Library
import LeanC.StaticConstruction
import LeanC.Contract.Table

/-! Bind table writers in checked source programs to positions in an
ordered pool. A literal's type, cell count and even its full initializer
do not identify the mutable object. -/
namespace LeanC.CProgram
open Clight Native.Static

/-- The source pool agrees with the modules and actual checked literals.
Only writer positions use `owner`. Several writers may intentionally use
one object. A lowering must still realize this particular assignment. -/
structure Tables (p : CProgram.{u}) (data : List CheckedStaticLiteral) (owner : Nat → Nat) : Prop where
  spec : ProgramMeetsSpec p
  modules : p.pool = p.mods.flatMap CModule.pool
  entries : p.pool = data.map cellEntry
  lookup : ∀ {slot} {lit : CheckedStaticLiteral} {update observe}
    {body : Returning lit update observe} {need} {ready : Admitted body need},
    programFindFunc p slot = some (.withSteps body ready) → data[owner slot]? = some lit

namespace Tables
variable {p q : CProgram.{u}} {data extra : List CheckedStaticLiteral} {left right : Nat → Nat}

/-- The offsets for code and data can differ. Keep both local choices
of sharing, with disjoint regions for the two pools. -/
def appendOwner (p : CProgram.{u}) (left right : Nat → Nat) (slot : Nat) : Nat :=
  if slot < (programFuncs p).length then left slot
  else p.pool.length + right (slot - (programFuncs p).length)

theorem host {slot f} (found : programFindFunc p slot = some f) :
    appendOwner p left right slot = left slot :=
  ite_eq_left (List.getElem?_eq_some_iff.mp found).choose

theorem library (p : CProgram.{u}) (left right : Nat → Nat) (slot : Nat) :
    appendOwner p left right ((programFuncs p).length + slot) = p.pool.length + right slot := by
  simp [appendOwner,Nat.not_lt.mpr (Nat.le_add_right _ _)]

theorem separate (h : Tables p data left)
    {i : Nat} {lit : CheckedStaticLiteral} {update observe}
    {body : Returning lit update observe} {need} {ready : Admitted body need}
    (found : programFindFunc p i = some (.withSteps body ready)) (right : Nat → Nat) (j : Nat) :
    appendOwner p left right i < appendOwner p left right ((programFuncs p).length + j) := by
  rw [host found,library,h.entries,List.length_map]
  exact Nat.lt_of_lt_of_le (List.getElem?_eq_some_iff.mp (h.lookup found)).choose (Nat.le_add_right _ _)

/-- Pool composition neither waives nor adds to the program-wide
requirements. Every library writer moves with its own object. -/
theorem appendLibrary_iff (h : Tables p data left) (k : Tables q extra right) :
    Tables (p.appendLibrary q) (data ++ extra) (appendOwner p left right) ↔
      ProgramMeetsSpec (p.appendLibrary q) := by
  refine ⟨fun ok => ok.spec,fun spec => ⟨spec,?_,?_,?_⟩⟩
  · simp only [appendLibrary,List.flatMap_append,h.modules,k.modules]
  · simp only [appendLibrary,List.map_append,h.entries,k.entries]
  intro slot lit update observe body need ready found
  by_cases prior : slot < (programFuncs p).length
  · unfold programFindFunc at found
    rw [library_functions,List.getElem?_append_left prior] at found
    have atHost := h.lookup (slot := slot) found
    rw [appendOwner,ite_eq_left prior,List.getElem?_append_left (List.getElem?_eq_some_iff.mp atHost).choose]
    exact atHost
  · obtain ⟨j,rfl⟩ := Nat.exists_eq_add_of_le (Nat.le_of_not_lt prior)
    rw [library_lookup] at found
    rw [library,h.entries,List.length_map,List.getElem?_append_right (Nat.le_add_right _ _),
      Nat.add_sub_cancel_left]
    exact k.lookup found

theorem footprint (h : Tables p data left) :
    programPoolCells p = (data.map fun l => l.source.values.length).sum := by
  rw [programPoolCells,h.entries]
  exact pool_cells data

end Tables

/-- Count the whole pool even when two entries have identical contents. -/
theorem library_pool_cells (p q : CProgram.{u}) :
    programPoolCells (p.appendLibrary q) = programPoolCells p + programPoolCells q := by
  simp [programPoolCells,appendLibrary]

end LeanC.CProgram

namespace LeanC.CFunc.VerifiedSteps
open Clight Native.Static Contracts.Table

/-- A verified writer supplies its own singleton library. The program
can additionally constrain the computed activation costs. -/
theorem tables {lit : CheckedStaticLiteral} {update observe}
    {body : Returning lit update observe} {ctx : DraftCtx} {c : TableContract lit}
    (h : VerifiedSteps ctx c body) (need : SourceRequirement)
    (fits : need ⟨h.definition.declaredTime⟩ ⟨h.definition.declaredMem⟩) :
    CProgram.Tables ⟨[⟨[h.definition],[cellEntry lit]⟩],0,[cellEntry lit],need⟩
      [lit] (fun _ => 0) := by
  refine ⟨mkProgramMeetsSpec _ ⟨_,rfl⟩ ?_ ?_ ?_ ?_ ?_,rfl,rfl,?_⟩
  · intro f present
    obtain rfl := List.mem_singleton.mp (show f ∈ [h.definition] from present)
    exact h.executable
  · intro s used
    change s ∈ collect exprCalls body ++ [] at used
    rw [body.no_calls] at used
    cases used
  · intro s used
    change s ∈ collect exprNested body ++ [] at used
    rw [body.no_nested] at used
    cases used
  · change need ⟨fun n => max 0 (h.definition.declaredTime n)⟩
      ⟨fun n => max 0 (h.definition.declaredMem n)⟩
    simpa only [Nat.zero_max] using fits
  · intro f present
    obtain rfl := List.mem_singleton.mp (show f ∈ [h.definition] from present)
    trivial
  · intro slot table u o b demand ok found
    have member : CFunc.withSteps b ok ∈ [h.definition] := List.mem_of_getElem? found
    have eq : table = lit := (CFunc.withSteps.inj (List.mem_singleton.mp member)).1
    rw [eq]
    rfl

end LeanC.CFunc.VerifiedSteps
