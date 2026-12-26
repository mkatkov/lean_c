import Lean.Elab.Command
import LeanC.Contract.MemoryModule
import Tests.TestConsumeRecord

open Lean in
run_cmd do
  for mod in (← getEnv).header.moduleNames do
    if Name.isPrefixOf `CompCert4Lean mod || Name.isPrefixOf `LeanC.Printer mod then
      throwError "Memory source contract imports {mod}"

/-! Hold the same argument types and activation bounds fixed. Challenge
the first-hit result, the suffix root, and the order of the stores. -/
namespace Tests.RecordClientBehavior
open LeanC LeanC.LibcScan LeanC.Native.Heap LeanC.BoundedScan
open LeanC.RecordClient
open LeanC.ConsumeRecord (movePlan clearPlan)
open Tests.ArgumentBinding Tests.ConsumeRecord

theorem library : Published providers := MemoryLibrary.publication

theorem hit :
    runs providers original 0 allBytes
      ⟨7,data,2,compacted,[0],[((0,0),3),((0,1),3),((0,2),0)]⟩ := by
  have run := of_post (ready 3) library valid entire (by decide) prefixRemoved
  rw [show memchr allBytes 7 = some 0 by decide +kernel] at run
  exact run

theorem miss : runs providers original 0 allBytes ⟨42,data,3,data,[0,1,2],[]⟩ := by
  have run := of_post (ready 3) library valid entire (by decide) absent
  rw [show memchr allBytes 42 = none by decide +kernel] at run
  exact run

theorem onePast : runs providers original 3 (n := 0) Fin.elim0 ⟨7,data,0,data,[],[]⟩ := by
  have run := of_post (ready 0) library valid emptySlice (by decide) empty
  rw [show memchr (n := 0) Fin.elim0 7 = none by decide +kernel] at run
  exact run

theorem emptySuffix :
    let mid := (movePlan valid frontSlice 1).final
    let y := (clearPlan frontSlice 1 mid).final
    runs providers original 0 front ⟨3,data,0,y,[0,1],[((0,0),0),((0,1),0)]⟩ := by
  intro mid y
  have run := of_post (ready 2) library valid frontSlice (by decide) endsAtMatch.1
  rw [show memchr front 3 = some 1 by decide +kernel] at run
  exact run

theorem subrange :
    let mid := (movePlan valid backSlice 0).final
    let y := (clearPlan backSlice 0 mid).final
    runs providers original 1 back ⟨3,data,1,y,[0],[((0,1),3),((0,2),0)]⟩ := by
  intro mid y
  have run := of_post (ready 2) library valid backSlice (by decide) subSlice.1
  rw [show memchr back 3 = some 0 by decide +kernel] at run
  exact run

/-- The specification of a search over a snapshot can stand in for the
live search because publication establishes the complete slice at entry. -/
def snapshot : Providers :=
  { providers with
    search := fun _ ref start xs => traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start) }

theorem snapshotPublished : Published snapshot := by
  refine ⟨?_,library.move,library.fill⟩
  intro h dn start n ref w xs ok s
  have check := library.search ok s
  change Contracts.Holds _ _ (LiveSearch.runs w ref start xs) _ _ at check
  rw [LiveSearch.runs_eq s] at check
  exact check

theorem replace : runs snapshot original 0 allBytes = runs providers original 0 allBytes :=
  substitution (ready 3) snapshotPublished library _ _ _

private def lastIndex {n : Nat} (i : Fin n) : Fin n := ⟨n-1,by have := i.isLt; omega⟩

/-- A candidate returning the last byte on every match still returns
a matching byte for the two equal delimiters in this example. -/
def later : Providers :=
  { providers with search := fun w ref start xs r =>
      ∃ actual, providers.search w ref start xs {r with result := actual} ∧
        r.result = actual.map (fun (i,_) => (lastIndex i,())) }

theorem laterRejected : ¬ Published later := by
  intro pub
  have actual := (library.search_iff valid entire (c := 3) (by decide)).mpr ⟨rfl,rfl,rfl⟩
  have late : later.search data original 0 allBytes ⟨(),3,some (2,()),3,[0,1]⟩ := by
    refine ⟨some (1,()),?_,rfl⟩
    rw [show scan (matchByte allBytes 3) 0 = some (1,()) by decide +kernel] at actual
    exact actual
  have wrong := ((pub.search_iff valid entire (c := 3) (by decide)).mp late).1
  exact (by decide +kernel : some ((2 : Fin 3),()) ≠ scan (matchByte allBytes 3) 0) wrong

/-- Choosing the destination as both roots is a legal move, of exactly
the required length and price. It leaves byte zero equal to seven. -/
def selfMove : Providers :=
  { providers with move := fun w ref start _ n => providers.move w ref start start n }

theorem selfMoveRejected : ¬ Published selfMove := by
  intro pub
  let p := ByteTransfer.move original 0 (by decide) valid frontSlice
  have actual : WriterHolds .move p (providers.move data original 0 0 2) :=
    (MemoryWriter.move_correct (dst := original) (start := 0) (MemoryWriter.linearReady .move)
      (by decide) valid frontSlice).toHolds
  have same := ((pub.move valid entire 0).iff valid).mp
    ((actual.iff valid).mpr ⟨rfl,rfl,rfl⟩)
  have bad : some (7 : Int) = some 3 := congrArg (fun y => y original.id 0) same.2.1
  contradiction

/-- This candidate keeps the entire final heap and returned pointer
but reverses the history. A two-byte clear detects the change. -/
def reversed : Providers :=
  { providers with fill := fun w ref start n c r =>
      providers.fill w ref start n c {r with history := r.history.reverse} }

theorem reversedRejected : ¬ Published reversed := by
  intro pub
  let mid := (movePlan valid entire 1).final
  have ok : ValidContents heap mid := (movePlan valid entire 1).final_valid valid
  let f := clearPlan entire 1 mid
  have bad := ((pub.fill entire 1 mid).iff ok (ret := (original.id,1))
    (y := f.final) (log := [((0,2),0),((0,1),0)])).mp
    (((library.fill entire 1 mid).iff ok).mpr ⟨rfl,rfl,rfl⟩)
  exact (by decide : [(2 : Nat),1] ≠ [1,2])
    (congrArg (List.map (fun e : ByteTransfer.Event => e.1.2)) bad.2.2)

end Tests.RecordClientBehavior
