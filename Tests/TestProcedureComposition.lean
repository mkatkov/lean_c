import Examples.ProcedureComposition
import LeanC.Contract.ProcedurePricing
import Tests.TestProcedurePublication

namespace Tests.ProcedureComposition
open LeanC LeanC.LibcLimits LeanC.MemoryLibrary LeanC.Procedure
open LeanC.RecordClient (procedure)
open Examples.ProcedureComposition
open Examples.CopyIndex (countLaw)
open Tests.ProcedurePublication (exactPrice)

/-- Both slots are typed correctly. A single lookup still cannot supply
the two different definitions, in either this library or any other. -/
theorem collision (lib : CProgram.{0}) :
    ¬(Prepared.threaded (invocation.thenLinear twiceProof repeatSites)).Links (programFindFunc lib) := by
  intro linked
  obtain ⟨l,r⟩ := (invocation.thenLinear_links twiceProof repeatSites).mp linked
  have bad := congrArg (fun f => CFunc.declaredTime f 0) (Option.some.inj (l.symm.trans r))
  have impossible : 60 = 129 := (RecordClient.cost 0).1.symm.trans (bad.trans (twiceCost 0).1)
  contradiction

def rates := registered.spec.prices loads

private theorem provider (n k : Nat) :
    (procedure.price k (rates n)).val = (procedure.price k loads).val :=
  congrArg ExactCount.val (prepared.price_stable loads (rates n).invoke k)

private theorem quote (n : Nat) :
    (rates n).invoke (repeatSites.globals ++ RecordClient.formals) consumerSite = procedure.price n loads :=
  consumerPrice loads n _

private theorem use (n : Nat) :
    ((Pair.call repeatSites.first procedure repeatSites.before).operationCharges none (rates n)).val =
      (procedure.price n loads).val + 1 := by
  change 0+(0+(0+(((rates n).invoke (repeatSites.globals ++ RecordClient.formals)
    consumerSite).val+1))) = _
  rw [quote]
  omega

theorem selected {n : Nat} (k : Fin (n+1)) :
    (twice.activation (n := n) k (rates n)).val =
      (procedure.price n loads).val + (procedure.price k.val loads).val + 2 := by
  change 0+(0+(0+((procedure.price n (rates n)).val+1))) +
      (0+(0+(0+((procedure.price k.val (rates n)).val+1)))) + 0 = _
  rw [provider,provider]
  omega

private theorem smaller {n : Nat} (k : Fin (n+1)) :
    (procedure.price k.val loads).val ≤ (procedure.price n loads).val := by
  rw [exactPrice,exactPrice]
  split <;> split <;> omega

theorem joint (n cap : Nat) :
    (twice.price n (rates n)).val ≤ cap ↔ 2 * ((procedure.price n loads).val + 1) ≤ cap := by
  have mono (k : Fin (n+1)) :
      (procedure.price k.val (rates n)).val ≤ (procedure.price n (rates n)).val := by
    rw [provider,provider]
    exact smaller k
  refine (repeatSites.full_iff countLaw procedure procedure (rates n) n
    (fun _ _ _ x y => Nat.max_le.mpr ⟨x,y⟩) mono ⟨cap⟩).trans ?_
  change (twice.activation (n := n) (Fin.last n) (rates n)).val ≤ cap ↔ _
  rw [selected,Fin.val_last]
  omega

def limited (cap : Nat → Nat) (n : Nat) :=
  (repeatSites.linear n).limiting (rates n) countLaw ⟨cap n⟩

/-- The price comes from the registry at each input size, including zero.
The unchanged prefix is possible, so both calls must fit at full length. -/
theorem admitted_iff (cap : Nat → Nat) :
    repeatSites.Admitted procedure procedure (limited cap) ↔
      ∀ n, 2 * ((procedure.price n loads).val + 1) ≤ cap n := by
  refine ⟨fun paid n => (joint n _).mp (paid.uniform n).2,fun fit => ?_⟩
  apply (Pair.limiting_iff (ctx := repeatSites.linear) countLaw rates (fun n => ⟨cap n⟩)).mpr
  refine ⟨repeatSites.accepted twiceClass,fun n => ?_⟩
  have budget := fit n
  have individual : ((Pair.call repeatSites.first procedure repeatSites.before).operationCharges none (rates n)).val
      ≤ cap n := by rw [use]; omega
  refine ⟨individual,individual,?_,?_,(joint n _).mpr budget⟩
  · change (procedure.price n (rates n)).val ≤
      ((rates n).invoke (repeatSites.globals ++ RecordClient.formals) consumerSite).val
    rw [provider,quote]
    exact Nat.le_refl _
  · intro k
    have path : (twice.activation (n := n) k (rates n)).val ≤ cap n := by
      rw [selected]
      have := smaller k
      omega
    refine ⟨?_,path,path⟩
    change (procedure.price k.val (rates n)).val ≤
      ((rates n).invoke (repeatSites.globals ++ RecordClient.formals) consumerSite).val
    rw [provider,quote]
    exact smaller k

example : repeatSites.Admitted procedure procedure
    (limited (fun n => if n = 0 then 4 else 6*n+6)) := by
  apply (admitted_iff _).mpr
  intro n
  rw [exactPrice]
  split <;> omega

example : ¬repeatSites.Admitted procedure procedure (limited (fun n => 6*n+5)) := by
  intro paid
  have short := (admitted_iff _).mp paid 3
  rw [exactPrice] at short
  contradiction

end Tests.ProcedureComposition
