import LeanC.Contract.TableBinding
import LeanC.Contract.Substitution
import LeanC.Library
import Tests.TestRegisteredContract
import Tests.TestUnifiedTable
import Tests.TestContractPropagation

/-! A single client computes a checked read from each imported writer.
The only provider-specific premise is publication at the selected slot. -/
namespace TestStatefulBinding
open LeanC LeanC.Clight LeanC.Native.Static LeanC.Contracts.Table LeanC.Contracts.TableRead
open LeanC.CFunc.VerifiedSteps (Published)
open Examples.CopyIndex TestRegisteredContract.Trial
open TestUnifiedTable (lift table_iff)

abbrev contract := lift promised
abbrev limits := constantContext []

variable {p : CProgram.{0}} {slot : Nat}

/-- Transfer the earlier examples to the shared contract, including
the dependency clause comparing pairs of runs. -/
theorem shared :
    Published p slot limits contract ↔ TestRegisteredContract.Publishes p slot limits promised := by
  constructor
  · rintro ⟨_,_,_,h,found⟩
    exact ⟨⟨_,_,_,(table_iff _ _ _).mpr h⟩,found⟩
  · rintro ⟨f,found⟩
    exact ⟨_,_,_,(table_iff _ _ _).mp f.valid,found⟩

theorem first : Published registry 0 limits contract := shared.mpr original
theorem second : Published other 0 limits contract := shared.mpr replacement
theorem wrong : ¬ Published bad 0 limits contract := fun h => wrong_rejected (shared.mp h)

variable (h : Published p slot limits contract)

/-- Keep the dependency extension but require only a count of the writes.
The same provider cannot also promise an empty write footprint. -/
def counted : TableContract lit := {contract with history := fun r => r.history.length = 2}

theorem write_obligations (pub : Published p slot limits contract) :
    Published p slot limits counted ∧
    ¬ Published p slot limits {counted with modifies := fun _ _ _ => False} := by
  constructor
  · apply pub.refine
    refine Contracts.Contract.Refines.of_permits (a := contract) (b := counted)
      (fun _ _ h => h) ?_ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩) (fun h => h.extensions)
    rintro r ⟨pre,post,frame,hist⟩
    have exactWrites : r.history = [middle,dst] := hist
    exact ⟨pre,post,frame,congrArg List.length exactWrites⟩
  · intro noWrites
    obtain ⟨_,_,body,h,found⟩ := pub
    have other := (CFunc.VerifiedSteps.published_iff (b := body) (ready := h.admitted) found).mp noWrites
    obtain ⟨s,ok⟩ := h.domain
    have trace : destinations body.action = [middle,dst] := h.checked.history _ ⟨s,ok,rfl⟩
    apply other.checked.modifies _ ⟨s,ok,rfl⟩ middle
    change middle ∈ destinations body.action
    rw [trace]
    exact .head _

theorem allowed (i : Input) : contract.requires () i.state := i.valid

theorem select (i : Input) (z : Int) (t : Contents lit)
    (post : contract.ensures () i.state z t) : z = i.index.val := by
  rw [post.1,i.first]
  exact (by decide : ∀ j : Fin 3, IntegerModel.convertInt .s32 j.val = j.val) i.index

theorem checked :
    CExpr.VerifiedTableRead (Published.budget p 17 3) contract h.found Input.state Input.index := by
  apply h.read allowed select 17 3 (by decide) (by decide)
  intro q hq
  apply (request_iff h.found h allowed select q).mpr
  obtain rfl := List.mem_singleton.mp hq
  intro a b ha hb agree
  obtain ⟨i,hi⟩ := ha
  obtain ⟨j,hj⟩ := hb
  have same := agree src rfl
  change (TestUnifiedTable.encode a).initial src = (TestUnifiedTable.encode b).initial src at same
  change (TestUnifiedTable.encode a).result = (TestUnifiedTable.encode b).result
  rw [hi,hj] at same ⊢
  exact dependent_read h.found (shared.mp h) i j same

def read := (checked h).expression

theorem observed (i : Input) :
    Copy.result h.producer.body Input.state Input.index i = i.state src ∧
    destinations h.producer.body.action = [middle,dst] := by
  have post := (client h.found (shared.mp h)).2.1 i
  exact ⟨post.1,post.2.2⟩

theorem shifted :
    let moved : Published (bad.appendLibrary registry) 1 limits contract :=
      (Published.transport (bad.library_lookup registry 0)).mpr first
    (exprCalls (read moved)).map CallSite.slot = [1] ∧
      ¬ Published (bad.appendLibrary registry) 0 limits contract := by
  intro moved
  refine ⟨(checked moved).calls,fun stale => wrong ?_⟩
  exact (Published.transport (CProgram.host_lookup registry (p := bad) (slot := 0) rfl)).mpr stale

theorem replacements :
    read first = read second ∧
    exprTimeFn (read second) 0 = 17 ∧ exprMemFn (read first) 0 = 3 :=
  ⟨rfl,rfl,rfl⟩

/-- Neither a larger work cap nor additional storage can make up for a
deficit in the other resource. The extension is rechecked on the load. -/
theorem tight (work cells : Nat) :
    CExpr.VerifiedTableRead (Published.budget registry work cells) contract first.found
      Input.state Input.index ↔ 17 ≤ work ∧ 3 ≤ cells := by
  rw [first.read_iff allowed select]
  exact ⟨fun h => ⟨h.1,h.2.1⟩,fun h => ⟨h.1,h.2,
    ((first.read_iff allowed select 17 3).mp (checked first)).2.2⟩⟩

/- A registered writer guarantees its own result dependency while the
caller’s load violates that clause for every resource cap. The common
write-history clause survives projection. -/
namespace Projection
open TestContractPropagation.Example

theorem stable :
    CExpr.VerifiedTableRead (Published.budget program 12 3) basic
      accepted.published.found inputs pick := by
  apply accepted.published.read allows chooses 12 3 (by decide) (by decide)
  intro q member
  exact (request_iff (b := copy) (ready := ready.admitted)
    rfl accepted.published allows chooses q).mpr (accepted.checked.extensions _ member)

theorem rejected (work cells : Nat) :
    ¬ CExpr.VerifiedTableRead (Published.budget program work cells) strongSpec
      published.found inputs pick := by
  intro h
  exact cannot_publish (((published.read_iff allows chooses work cells).mp h).2.2
    dependsOnFirst (.head _))

end Projection
end TestStatefulBinding
