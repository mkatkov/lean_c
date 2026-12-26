import LeanC.Contract.MemoryModule
import LeanC.Contract.ProcedureRegistry

/-! Save the input scalar across a call with a different delimiter.
Use the saved scalar and the returned count together on the live prefix. -/
namespace Examples.BoundProcedure
open LeanC LeanC.Procedure LeanC.Clight.IntegerModel
open LeanC.MemoryLibrary
open LeanC.RecordClient (procedure)

def mix (gs : List Type) : Argument gs where
  term := .bitwise .bitXor .s32 rfl (Argument.forward gs).term (Argument.fromCount gs).term
  value n c := bitAt .bitXor .s32 c (convertInt .s32 n)
  evaluates n c hn hc := .bitwise _ rfl
    ((Argument.forward gs).evaluates n c hn hc) ((Argument.fromCount gs).evaluates n c hn hc)

def sites := invocation.sites invocation consumerAt consumerAt
  (.constant _ 7 (by decide)) (mix _)

def body := sites.body procedure procedure
def proof : body.Invocation .count := invocation.thenLinear invocation sites
def program := library.addEntry (.withProcedure body (.threaded proof))

theorem registry : program.LibraryRegistry :=
  registered.compose rfl invocation invocation consumerAt consumerAt
    (.constant _ 7 (by decide)) (mix _)

theorem lookup : programFindFunc program 6 = some (.withProcedure body (.threaded proof)) :=
  CProgram.ScalarRegistry.installed library _

theorem cost (n : Nat) : body.work.val n = 131 + 104*n ∧ body.cells.val n = 16 := by
  have base : procedure.work.val n = 60+n*52 ∧ procedure.cells.val n = 13 := RecordClient.cost n
  have total := sites.cost procedure procedure n
  have ops : sites.overhead = 11 := rfl
  unfold body
  omega

theorem short (n : Nat) :
    ¬sites.Admitted procedure procedure (fun i => (sites.linear i).requiring
      (fun w _ => w.val n ≤ 129 + 104*n)) := by
  intro paid
  have bound : body.work.val n ≤ 129 + 104*n := (paid.accepted n).2.2
  have := cost n
  omega

end Examples.BoundProcedure
