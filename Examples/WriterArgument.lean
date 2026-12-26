import LeanC.Contract.MemoryModule
import LeanC.Contract.ProcedureRegistry

/-! The result of a writing call supplies the pointer argument of
a count-returning consumer. Both functions are ordinary library imports. -/
namespace Examples.WriterArgument
open LeanC LeanC.Procedure LeanC.MemoryLibrary
open LeanC.RecordClient (procedure)

def fillInvocation : MemoryWriter.fill.procedure.Invocation .address :=
  .fill MemoryWriter.fill.linearReady

theorem fillAt : programFindFunc library 2 = some (writer .fill) :=
  CProgram.ScalarRegistry.preserved _ (writerAt .fill)

def sites := fillInvocation.sites invocation fillAt consumerAt
  (.constant _ 3 (by decide)) (.forward _)

def body := sites.body MemoryWriter.fill.procedure procedure
def proof : body.Invocation .count := fillInvocation.thenLinear invocation sites
def program := library.addEntry (.withProcedure body proof.prepared)

theorem registry : program.LibraryRegistry :=
  registered.compose rfl fillInvocation invocation fillAt consumerAt
    (.constant _ 3 (by decide)) (.forward _)

theorem lookup : programFindFunc program 6 = some (.withProcedure body proof.prepared) :=
  CProgram.ScalarRegistry.installed library _

theorem cost (n : Nat) : body.work.val n = 71 + 61*n ∧ body.cells.val n = 16 := by
  have base : procedure.work.val n = 60+n*52 ∧ procedure.cells.val n = 13 := RecordClient.cost n
  have writerCost := Procedure.fill_cost n
  have total := sites.cost MemoryWriter.fill.procedure procedure n
  have ops : sites.overhead = 8 := rfl
  unfold body
  omega

end Examples.WriterArgument
