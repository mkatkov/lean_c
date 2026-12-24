import LeanC.Contract.SizedCall
import Tests.TestLibcRegistrySource
import Tests.TestLibcDifference

/-!
Can one client select the right executable definition and price at
each of two pointer-taking declarations? The appended libraries store
both admitted bodies and retain the original absolute slots.
-/
namespace Tests.LibcRegister

open LeanC LeanC.BoundedScan LeanC.Tests.LibcLink LeanC.LibcLimits
open Examples.CopyIndex (countLaw)

abbrev compareFormals := Traversal.compare.formals
abbrev compareParams := Traversal.compare.params

def compareWork := Traversal.compare.work.val
def compareCells := Traversal.compare.cells.val

def compareDecl : CFunc.{0} := .withTraversal .compare LibcDifference.ready
def searchDecl : CFunc.{0} := .withTraversal .search LibcFunction.ready
def compareLib : CProgram.{0} := { mods := [⟨[compareDecl],[]⟩], main := 0, pool := [] }
def searchLib : CProgram.{0} := { mods := [⟨[searchDecl],[]⟩], main := 0, pool := [] }
def declarations := compareLib.appendLibrary searchLib

theorem compareFound : programFindFunc declarations 0 = some compareDecl :=
  CProgram.host_lookup searchLib (p := compareLib) rfl

theorem searchFound : programFindFunc declarations 1 = some searchDecl :=
  (compareLib.library_lookup searchLib 0).trans rfl

theorem registered : ProgramMeetsSpec declarations := by
  refine mkProgramMeetsSpec _ ⟨_,compareFound⟩ ?_ ?_ ?_
  · intro f h
    change f ∈ [compareDecl,searchDecl] at h
    simp only [List.mem_cons,List.not_mem_nil,or_false] at h
    rcases h with rfl | rfl <;> exact .traversal
  · intro _ h; cases h
  · intro _ h; cases h

abbrev compareScope := (programFuncs declarations).map CFunc.signature ++ compareFormals

def compareArg (i : Fin compareFormals.length) :
    @CExpr (ScopedDraft compareScope) _ (compareFormals.get i) (compareParams.witnessAt i) :=
  localArg declarations compareParams i

theorem compareResolved : callResolves declarations 0
    (CFunctionType compareParams false CInt32Type) compareWork compareCells :=
  ⟨_,compareFound,funcMatchesCall_refl _⟩

def compareCall :=
  compareDecl.invoke (localRef compareResolved compareFormals) rfl compareArg

abbrev searchCall := LibcRegistry.source compareLib

def compareSite : CallSite := ⟨0,compareDecl.signature,compareWork,compareCells⟩
abbrev searchSite := LibcRegistry.site compareLib

theorem selections :
    exprCalls compareCall = [compareSite] ∧ exprCalls searchCall = [searchSite] ∧
    compareSite.slot ≠ searchSite.slot := ⟨rfl,rfl,by decide⟩

/-- Price both imports from their source expressions. For each use
n will be constrained by the last saved argument of the call. -/
def limits {slots : List Type} {α : Type} [IsCType α] (scope : List Type)
    (site : CallSite) (probe : CExpr (ScopedDraft slots) α) (n t s cap : Nat) :=
  ((ScopedDraft.empty scope).requiring (fun w m => w.val n ≤ t ∧ m.val n ≤ s)).limiting
    (SizedCall.quote site.slot (SizedCall.activation probe 3) id n loads) countLaw ⟨cap⟩

def searchBudget (n : Nat) :=
  limits (LibcRegistry.callerScope compareLib) searchSite LibcMemchr.probeExpr n (8+10*n) 4 (n+1)

def compareBudget (n : Nat) :=
  limits compareScope compareSite LibcLimits.difference n (8+12*n) 5 (n*2+1)

theorem searchPaid (n : Nat) :
    CExpr.ResourceProof (searchBudget n) searchCall ∧
    (searchBudget n).coversCall (LibcRegistry.callerScope compareLib) searchSite (SizedCall.activation LibcMemchr.probeExpr 3 n) := by
  have paid := LibcRegistry.caller_paid compareLib n
  unfold searchBudget
  rw [Nat.mul_comm 10 n]
  exact paid

theorem comparePaid (n : Nat) :
    CExpr.ResourceProof (compareBudget n) compareCall ∧
    (compareBudget n).coversCall compareScope compareSite (SizedCall.activation LibcLimits.difference 3 n) := by
  have price := SizedCall.quote_same compareSite
    (SizedCall.activation LibcLimits.difference 3) id n loads compareScope
  refine ⟨.derive ?_ ⟨trivial,?_⟩,?_⟩
  · rw [ScopedDraft.standardAdmits_iff]
    change True ∧ 3 + ((scanWork LibcLimits.difference).val n + 1) + 1 ≤ 8 + 12*n ∧
      Nat.max 0 (Nat.max 0 (Nat.max 0 ((scanCells LibcLimits.difference).val n + 1 + 3))) ≤ 5
    simp only [LibcDifference.costs,Nat.zero_max]
    exact ⟨trivial,by omega,by decide⟩
  · change 0 + (0 + (0 + (((SizedCall.quote compareSite.slot
      (SizedCall.activation LibcLimits.difference 3) id n loads).invoke compareScope compareSite).val + 1))) ≤ _
    rw [price]
    change 0 + (0 + (0 + ((charges LibcLimits.difference n loads).val + 0 + 1))) ≤ n * 2 + 1
    simp [two_buffers]
  · exact SizedCall.covers_activation (e := LibcLimits.difference) (arity := 3)
      rfl id n loads countLaw ⟨n*2+1⟩ (by trivial)

end Tests.LibcRegister
