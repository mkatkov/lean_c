import LeanC.Contract.Composition

namespace TestContractComposition
open LeanC.Contracts LeanC.Contracts.Composition

/-- Stability under removal of executions does not imply stability
under composition. A constant return can conceal a state change that
a later operation reads. This is a counterexample on abstract runs. -/
def sameResult : Clause Unit Int Bool (List Empty) :=
  fun runs => ∀ a b, runs a → runs b → a.initial = b.initial → a.result = b.result

theorem result_only : Hereditary sameResult ∧ ¬ Stable pass sameResult := by
  refine ⟨fun _ _ sub h a b ha hb => h a b (sub _ ha) (sub _ hb),?_⟩
  intro closed
  let left : Runs Unit Bool Empty := fun r => r.result = 0
  let right : Runs Unit Bool Empty := fun r => r.result = if r.initial then 1 else 0
  have a : sameResult left := fun _ _ ha hb _ => ha.trans hb.symm
  have b : sameResult right := by
    intro x y hx hy eq
    unfold right at hx hy
    rw [hx,hy,eq]
  have runs (v : Bool) : join pass left (fun _ => right)
      ⟨(),false,if v then 1 else 0,v,[]⟩ :=
    ⟨⟨(),false,0,v,[]⟩,⟨(),v,if v then 1 else 0,v,[]⟩,_,rfl,rfl,rfl,rfl,rfl,rfl⟩
  exact (by decide : (0 : Int) ≠ 1)
    (closed left (fun _ => right) a (fun _ => b) _ _ (runs false) (runs true) rfl)

end TestContractComposition

namespace TestContractComposition.Guard
open LeanC LeanC.Native LeanC.Clight LeanC.Contracts LeanC.Contracts.Composition

def zero := Control.ofI32 (.literal 0 rfl : I32 DraftCtx)
def spec : Spec Unit IntegerBindings Empty where
  requires _ _ := True
  ensures _ s z t := z = 0 ∧ t = s
  modifies _ _ _ := False
  history r := r.history = []
  time _ := 0
  memory _ := 0

theorem literal :
    Holds spec writes (source zero spec) ⟨fun _ => 0⟩ ⟨fun _ => 0⟩ := by
  have eval (s : IntegerBindings) : Control.EvalIn s zero 0 0 :=
    .i32 (src := I32Bindings.empty) (.literal rfl) (by intro _ _ h; cases h)
  constructor
  · exact fun _ s h => ⟨_,⟨_,_,_,h,eval s,rfl⟩,rfl,rfl⟩
  · exact fun _ _ => trivial
  · rintro _ ⟨s,_,_,_,h,rfl⟩
    exact ⟨(h.unique (eval s)).1,rfl⟩
  · exact fun _ _ j => nomatch j
  · rintro _ ⟨_,_,_,_,_,rfl⟩; rfl
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro _ h; cases h

def skipped := {spec with requires := fun _ _ => False}

theorem unreachable :
    Holds skipped writes (source zero skipped) ⟨fun _ => 0⟩ ⟨fun _ => 0⟩ := by
  have never : ∀ r, ¬ source zero skipped r := by
    rintro _ ⟨_,_,_,h,_⟩
    exact h
  exact ⟨fun _ _ h => False.elim h,fun _ h => False.elim (never _ h),
    fun _ h => False.elim (never _ h),fun _ h => False.elim (never _ h),
    fun _ h => False.elim (never _ h),literal.bounds,by intro _ h; cases h⟩

theorem verified : CExpr.VerifiedControl emptyDraft (select spec skipped spec [])
    (.tern zero zero zero rfl) :=
  guarded (ctx := emptyDraft) (p := zero) (q := zero) (u := zero) rfl
    (.derive trivial) ⟨fun _ => none,trivial⟩ literal unreachable literal
    (by intro _ _ x _ _ h; rw [h.1]; exact True.intro)
    (by intro _ h; cases h)

theorem ready : Control.Prepared emptyDraft (.tern zero zero zero rfl)
    (fun _ : Unit => fun _ => none) (fun _ => 0) := by
  refine Composition.prepare verified _ _ (fun _ => trivial) ?_
  rintro _ _ _ ⟨x,_,_,left,yes,eq⟩
  have hx : x = 0 := left.1
  subst x
  exact (Option.some.inj eq).symm.trans yes.1

theorem no_empty_entry (ctx : DraftCtx) :
    ¬ CExpr.VerifiedControl ctx skipped zero :=
  fun h => h.domain.elim fun _ impossible => impossible

end TestContractComposition.Guard
