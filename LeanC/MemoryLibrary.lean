import LeanC.Contract.ReaderCost
import LeanC.Contract.Traversal
import LeanC.Library

/-! The memory module has five absolute slots. All declarations carry
the joint linear-time and constant-space obligation, including on
each operand and on each complete activation. -/
namespace LeanC.MemoryLibrary

def reader (op : Traversal) : CFunc.{0} := .withTraversal op (readReady op)
def writer (op : MemoryWriter) : CFunc.{0} := .withTransfer op op.linearReady

def declarations : CProgram.{0} where
  mods := [⟨[reader .compare,reader .search,writer .fill,writer .copy,writer .move],[]⟩]
  main := 0
  pool := []
  requiresCost := requirement

theorem members {f} : f ∈ programFuncs declarations ↔
    (∃ op, f = reader op) ∨ (∃ op, f = writer op) := by
  change f ∈ [reader .compare,reader .search,writer .fill,writer .copy,writer .move] ↔ _
  simp only [List.mem_cons,List.not_mem_nil,or_false]
  constructor
  · rintro (rfl|rfl|rfl|rfl|rfl)
    · exact .inl ⟨.compare,rfl⟩
    · exact .inl ⟨.search,rfl⟩
    · exact .inr ⟨.fill,rfl⟩
    · exact .inr ⟨.copy,rfl⟩
    · exact .inr ⟨.move,rfl⟩
  · rintro (⟨op,rfl⟩|⟨op,rfl⟩) <;> cases op <;> simp

theorem worst (n : Nat) :
    programWorstTime declarations n ≤ 7 + 25*n ∧ programWorstMem declarations n ≤ 5 := by
  have a := traversalCap .compare n
  have b := traversalCap .search n
  have c := MemoryWriter.cap .fill n
  have d := MemoryWriter.cap .copy n
  have e := MemoryWriter.cap .move n
  change max (max (max (max (max 0 (Traversal.compare.work.val n))
    (Traversal.search.work.val n)) (MemoryWriter.fill.work.val n))
      (MemoryWriter.copy.work.val n)) (MemoryWriter.move.work.val n) ≤ _ ∧
    max (max (max (max (max 0 (Traversal.compare.cells.val n))
    (Traversal.search.cells.val n)) (MemoryWriter.fill.cells.val n))
      (MemoryWriter.copy.cells.val n)) (MemoryWriter.move.cells.val n) ≤ _
  simp only [Nat.max_le]
  exact ⟨⟨⟨⟨⟨⟨Nat.zero_le _,a.1⟩,b.1⟩,c.1⟩,d.1⟩,e.1⟩,
    ⟨⟨⟨⟨⟨Nat.zero_le _,a.2⟩,b.2⟩,c.2⟩,d.2⟩,e.2⟩⟩

theorem registry : declarations.LibraryRegistry := by
  refine ⟨mkProgramMeetsSpec declarations ⟨reader .compare,rfl⟩ ?_ ?_ ?_ ?_
    (programLinksOfNoCalls rfl) rfl,?_,rfl,?_⟩
  · intro f member
    rcases members.mp member with ⟨_,rfl⟩|⟨_,rfl⟩
    · exact .traversal
    · exact .procedure
  · exact fun _ used => False.elim (List.not_mem_nil used)
  · exact fun _ used => False.elim (List.not_mem_nil used)
  · apply classify
    intro n
    exact ⟨Nat.le_trans (worst n).1 (Nat.add_le_add_right (by decide) _),(worst n).2⟩
  · intro f member
    rcases members.mp member with ⟨_,rfl⟩|⟨_,rfl⟩ <;> trivial
  · intro mod member
    cases List.mem_singleton.mp member
    rfl

end LeanC.MemoryLibrary
