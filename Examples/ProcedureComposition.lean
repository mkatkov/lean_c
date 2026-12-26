import LeanC.Contract.MemoryModule
import LeanC.Contract.ProcedureRegistry

/-! Call the same consumer twice in one procedure and reuse that
procedure as a single import of the next one. All costs are source costs. -/
namespace Examples.ProcedureComposition
open LeanC LeanC.MemoryLibrary
open LeanC.RecordClient (procedure)
open LeanC.Procedure (Pair)

def repeatSites := invocation.sites invocation consumerAt consumerAt
def twice := repeatSites.body procedure procedure
def twiceProof : twice.Invocation .count := invocation.thenLinear invocation repeatSites
def twicePrepared : twice.Prepared := .threaded twiceProof
def withTwice := library.addEntry (.withProcedure twice twicePrepared)

theorem twiceAt : programFindFunc withTwice 6 = some (.withProcedure twice twicePrepared) :=
  CProgram.ScalarRegistry.installed library _

theorem twiceRegistered : withTwice.LibraryRegistry :=
  registered.compose rfl invocation invocation consumerAt consumerAt

theorem originalAt : programFindFunc withTwice 5 = some consumer :=
  CProgram.ScalarRegistry.preserved _ consumerAt

def extendSites := twiceProof.sites invocation twiceAt originalAt
def thrice := extendSites.body twice procedure
def thriceProof : thrice.Invocation .count := twiceProof.thenLinear invocation extendSites
def thricePrepared : thrice.Prepared := .threaded thriceProof
def withThrice := withTwice.addEntry (.withProcedure thrice thricePrepared)

theorem thriceAt : programFindFunc withThrice 7 = some (.withProcedure thrice thricePrepared) :=
  CProgram.ScalarRegistry.installed withTwice _

theorem thriceRegistered : withThrice.LibraryRegistry :=
  twiceRegistered.compose rfl twiceProof invocation twiceAt originalAt

theorem twiceClass : requirement twice.work twice.cells := twiceProof.complexity

theorem thriceClass : requirement thrice.work thrice.cells := thriceProof.complexity

theorem twiceCost (n : Nat) :
    twice.work.val n = 129+n*104 ∧ twice.cells.val n = 16 := by
  have base : procedure.work.val n = 60+n*52 ∧ procedure.cells.val n = 13 := RecordClient.cost n
  have : repeatSites.overhead = 9 := rfl
  have := repeatSites.cost procedure procedure n
  unfold twice
  omega

theorem thriceCost (n : Nat) :
    thrice.work.val n = 198+n*156 ∧ thrice.cells.val n = 19 := by
  have base : procedure.work.val n = 60+n*52 ∧ procedure.cells.val n = 13 := RecordClient.cost n
  have : extendSites.overhead = 9 := rfl
  have := extendSites.cost twice procedure n
  have := twiceCost n
  unfold thrice
  omega

/-- Even when the previous two-call procedure fits, its price cannot
pay for the next procedure's complete activation. -/
theorem rejects (n work cells : Nat) (short : work < 198+n*156 ∨ cells < 19) :
    ¬extendSites.Admitted twice procedure (fun i => (extendSites.linear i).requiring
      (fun t m => t.val n ≤ work ∧ m.val n ≤ cells)) := by
  intro paid
  have cap : thrice.work.val n ≤ work ∧ thrice.cells.val n ≤ cells :=
    (paid.accepted n).2.2
  have := thriceCost n
  omega

variable {R : Type} [CResourceType R] [CResource R] (model : SourceCharges R)

theorem twicePrice (n : Nat) (slots : List Type) :
    (twiceRegistered.spec.prices model n).invoke slots (Pair.site extendSites.first twice) =
      twice.price n model :=
  twiceRegistered.spec.lookupPrice model n twiceAt .procedure slots

theorem thricePrice (n : Nat) (slots : List Type) :
    (thriceRegistered.spec.prices model n).invoke slots
      ⟨7,thrice.signature,thrice.work.val,thrice.cells.val⟩ = thrice.price n model :=
  thriceRegistered.spec.lookupPrice model n thriceAt .procedure slots

/-- Every possible prefix, including an empty or unchanged one, is
covered by the price obtained from the final extended registry. -/
theorem covered (law : SourceLaw R) (slots : List Type) (n : Nat) (k : Fin (n+1)) :
    law.covers (thrice.activation (n := n) k model)
      ((thriceRegistered.spec.prices model n).invoke slots
        ⟨7,thrice.signature,thrice.work.val,thrice.cells.val⟩) :=
  thricePrepared.registered model thriceRegistered.spec thriceAt law slots (n := n) k

/-- Use the extended registry to price a caller with an extra limit. -/
def priced (law : SourceLaw R) (limit : Nat → R) (n : Nat) : extendSites.Local :=
  (extendSites.linear n).limiting (twiceRegistered.spec.prices model n) law (limit n)

/-- A registry quote at the original size suffices for the second
call exactly when it covers the provider at the selected prefix size.
An extension's prices need not be monotone. -/
theorem prefix_iff (law : SourceLaw R) (limit : Nat → R) (n : Nat) (k : Fin (n+1)) :
    (priced model law limit n).coversCall (extendSites.globals ++ RecordClient.formals)
      (Pair.site extendSites.second procedure) (procedure.price k.val) ↔
    law.covers (procedure.price k.val model) (procedure.price n model) := by
  let rates := twiceRegistered.spec.prices model n
  have actual : procedure.price k.val rates = procedure.price k.val model :=
    prepared.price_stable model rates.invoke k.val
  have quote : rates.invoke (extendSites.globals ++ RecordClient.formals)
      (Pair.site extendSites.second procedure) = procedure.price n model :=
    twiceRegistered.spec.lookupPrice model n
      (CProgram.ScalarRegistry.preserved _ consumerAt) .procedure _
  change True ∧ law.covers (procedure.price k.val rates)
    (rates.invoke _ (Pair.site extendSites.second procedure)) ↔ _
  rw [actual,quote,true_and]

theorem rejectsUnderpriced (law : SourceLaw R) (limit : Nat → R) (n : Nat) (k : Fin (n+1))
    (short : ¬law.covers (procedure.price k.val model) (procedure.price n model)) :
    ¬extendSites.Admitted twice procedure (priced model law limit) :=
  fun paid => short ((prefix_iff model law limit n k).mp (paid.right n k))

end Examples.ProcedureComposition
