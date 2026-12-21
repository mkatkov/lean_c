import LeanC.Contract.TableRead
import Examples.SourceObjects

namespace TestContractPropagation.Example
open LeanC LeanC.Clight LeanC.Native.Static LeanC.Contracts LeanC.Contracts.Table
open CFunc.VerifiedSteps (Published published_iff)
open Examples.CopyIndex LeanC.Contracts.TableRead

/-- The two valid inputs agree on the first and last cells. The middle
cell is the subscript selected by the call on both inputs. -/
def inputs (i : Bool) : Contents lit := fun j =>
  if j = middle ∧ i then 2 else data 1 j

def pick (_ : Bool) : Cell lit := middle

def sameWrites : Extra lit := fun rs => ∀ a b, rs a → rs b → a.history = b.history

def dependsOnFirst : Extra lit :=
  fun rs => ∀ a b, rs a → rs b → a.initial src = b.initial src → a.result = b.result

theorem hereditary : Hereditary dependsOnFirst :=
  fun _ _ sub h a b ha hb => h a b (sub _ ha) (sub _ hb)

def basic : TableContract lit where
  requires _ s := ∃ i, s = inputs i
  ensures _ s z t := z = 1 ∧ t dst = s src
  modifies _ _ j := j = dst
  history r := r.history = [dst]
  time _ := 9
  memory _ := 3
  extensions := [sameWrites]

abbrev strongSpec := basic.extend dependsOnFirst
abbrev limits := constantContext []
abbrev caller := constantContext slots

theorem valid : ∀ i, Valid lit (inputs i) := by unfold Valid; decide
theorem allows (i : Bool) : basic.requires () (inputs i) := ⟨i,rfl⟩
theorem chooses (i : Bool) (z : Int) (t : Contents lit)
    (post : basic.ensures () (inputs i) z t) : z = (pick i).val := post.1

theorem writer : CFunc.VerifiedSteps limits strongSpec copy := by
  have base : CFunc.VerifiedSteps limits basic copy := by
    refine ⟨ready.admitted,⟨_,allows false⟩,?_,⟨⟨?_,?_,?_,?_,?_,?_,?_⟩,
      ready.admitted.accepted,trivial⟩⟩
    · rintro _ ⟨i,rfl⟩; exact valid i
    · exact fun _ s ok => ⟨_,⟨s,ok,rfl⟩,rfl,rfl⟩
    · rintro _ ⟨_,ok,rfl⟩; exact ok
    · rintro _ ⟨_,⟨i,rfl⟩,rfl⟩
      cases i <;> exact ⟨rfl,rfl⟩
    · rintro _ ⟨_,_,rfl⟩ j mem
      exact List.mem_singleton.mp mem
    · rintro _ ⟨_,_,rfl⟩; rfl
    · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
    · intro q hq
      obtain rfl := List.mem_singleton.mp hq
      rintro _ _ ⟨_,_,rfl⟩ ⟨_,_,rfl⟩; rfl
  refine CFunc.VerifiedSteps.extend_iff.mpr ⟨base,?_⟩
  exact fun a b ha hb _ => (base.checked.ensures a ha).1.trans (base.checked.ensures b hb).1.symm

def program : CProgram.{0} :=
  {registry with mods := [⟨[writer.definition],[cellEntry lit]⟩]}

theorem published : Published program 0 limits strongSpec := ⟨_,_,_,writer,rfl⟩

theorem prepared : Copy.Prepared copy callee inputs pick caller :=
  Copy.prepareConstant copy callee inputs pick ready.admitted.writable valid (by decide)

/-- The very same program publishes both contracts and the caller has
the same domain as the callee. Only the observation changes. -/
abbrev Checked (c : TableContract lit) :=
  CExpr.VerifiedTableRead (p := program) (slot := 0) (b := copy)
    (limits := limits) (ready := ready.admitted) caller c rfl inputs pick

theorem accepted : Checked basic := by
  have pub : Published program 0 limits basic :=
    ⟨_,_,_,(CFunc.VerifiedSteps.extend_iff.mp writer).1,rfl⟩
  apply (propagation_iff (ctx := caller) (b := copy) (ready := ready.admitted)
    rfl pub allows chooses ready.admitted).mpr
  refine ⟨prepared.invocation,prepared.accounted,prepared.resources,?_⟩
  intro q hq
  obtain rfl := List.mem_singleton.mp hq
  rintro _ _ ⟨a,_,ha,_,_,rfl⟩ ⟨b,_,hb,_,_,rfl⟩
  exact (writer.checked.history a ha).trans (writer.checked.history b hb).symm

theorem rejected : ¬ Checked strongSpec := by
  intro h
  have dep := h.checked.extensions dependsOnFirst (.head _)
  exact (by decide : (0 : Int) ≠ 2) (dep _ _ ⟨false,rfl⟩ ⟨true,rfl⟩ rfl)

/-- The stronger request already fails at publication. -/
theorem cannot_publish :
    ¬ Published program 0 limits (strongSpec.extend
      (fun rs => dependsOnFirst (project inputs rs))) := by
  rw [request_iff (b := copy) (ready := ready.admitted) rfl published allows chooses]
  exact fun dep => (by decide : (0 : Int) ≠ 2) (dep _ _ ⟨false,rfl⟩ ⟨true,rfl⟩ rfl)

end TestContractPropagation.Example
