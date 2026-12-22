import LeanC.Contract.Table
import Examples.SourceObjects

/-! An experiment on the existing parameterless, straight-line table functions.
The entry state is the table. Histories here observe ordered write destinations.
All costs are the existing source bounds for the body including its return. -/
namespace TestContractCore
open LeanC LeanC.Clight LeanC.Native.Static

structure Execution (lit : CheckedStaticLiteral) where
  initial : Contents lit
  final : Contents lit
  result : Int
  writes : List (Fin lit.source.count)

abbrev Behavior (lit : CheckedStaticLiteral) := Execution lit → Prop
abbrev Clause (lit : CheckedStaticLiteral) := Behavior lit → Prop

structure Contract (lit : CheckedStaticLiteral) where
  requires : Contents lit → Prop
  ensures : Contents lit → Int → Contents lit → Prop
  modifies : Contents lit → Fin lit.source.count → Prop
  history : Execution lit → Prop
  time : Nat → Nat
  memory : Nat → Nat
  extensions : List (Clause lit) := []

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
  {observe : Contents lit → Int}

def Contract.extend (c : Contract lit) (p : Clause lit) :=
  {c with extensions := p :: c.extensions}

export LeanC.Contracts.Table (destinations untouched)

def run (b : Returning lit update observe) (s : Contents lit) : Execution lit :=
  ⟨s,(b.run s).1,(b.run s).2,destinations b.action⟩

def behavior (b : Returning lit update observe) (pre : Contents lit → Prop) : Behavior lit :=
  fun e => ∃ s, pre s ∧ run b s = e

/-- The precondition fixes the entire domain. No alternative run relation,
input subtype, cost declaration or location summary is supplied by the user. -/
structure Satisfies (ctx : DraftCtx) (c : Contract lit) (b : Returning lit update observe) : Prop where
  admitted : Admitted b ctx.requiresCost
  resources : ctx.requiresResources ((CFunc.withSteps.{0} b admitted).sourceCharges.get rfl 0)
  domain : ∃ s, c.requires s
  valid : ∀ s, c.requires s → Valid lit s
  ensures : ∀ s, c.requires s → c.ensures s (run b s).result (run b s).final
  modifies : ∀ s, c.requires s → ∀ j ∈ (run b s).writes, c.modifies s j
  history : ∀ s, c.requires s → c.history (run b s)
  bounds : ∀ n, (CFunc.withSteps.{0} b admitted).declaredTime n ≤ c.time n ∧
    (CFunc.withSteps.{0} b admitted).declaredMem n ≤ c.memory n
  extensions : ∀ p ∈ c.extensions, p (behavior b c.requires)

structure Function (ctx : DraftCtx) (c : Contract lit) where
  update : Contents lit → Contents lit
  observe : Contents lit → Int
  body : Returning lit update observe
  valid : Satisfies ctx c body

def Function.definition {ctx : DraftCtx} {c : Contract lit} (f : Function ctx c) : CFunc.{0} :=
  .withSteps f.body f.valid.admitted

theorem extend_iff (ctx : DraftCtx) (c : Contract lit) (b : Returning lit update observe)
    (p : Clause lit) :
    Satisfies ctx (c.extend p) b ↔ Satisfies ctx c b ∧ p (behavior b c.requires) := by
  constructor
  · intro h
    exact ⟨{h with extensions := fun q hq => h.extensions q (.tail p hq)},h.extensions p (.head _)⟩
  · rintro ⟨h,hp⟩
    refine {h with extensions := ?_}
    intro q hq
    rcases List.mem_cons.mp hq with rfl | rest
    · exact hp
    · exact h.extensions q rest

theorem Satisfies.frame {ctx : DraftCtx} {c : Contract lit} {b : Returning lit update observe}
    (h : Satisfies ctx c b) (s : Contents lit) (hs : c.requires s) (j : Fin lit.source.count)
    (away : ¬ c.modifies s j) : (run b s).final j = s j :=
  untouched b.action s j fun mem => away (h.modifies s hs j mem)

namespace Example
open Examples.CopyIndex LeanC.Clight.IntegerModel

/-- The table can contain any valid U16 values on entry. -/
def spec : Contract Examples.CopyIndex.lit where
  requires := Valid _
  ensures s z t := z = convertInt .s32 (s src) ∧ t middle = s src ∧ t dst = s src
  modifies _ j := j = middle ∨ j = dst
  history e := e.writes = [middle,dst]
  time _ := 14
  memory _ := 3

def writer : Function (constantContext []) spec where
  update := _
  observe := _
  body := twice
  valid := {
    admitted := twice_ready.admitted
    resources := trivial
    domain := ⟨_,initial_valid _⟩
    valid := fun _ h => h
    ensures := fun _ _ => ⟨rfl,rfl,rfl⟩
    modifies := by
      intro s _ j hj
      change j ∈ [middle,dst] at hj
      exact (List.mem_cons.mp hj).imp_right List.mem_singleton.mp
    history := fun _ _ => rfl
    bounds := fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
    extensions := by intro _ h; cases h
  }

theorem registered : writer.definition = Examples.CopyIndex.definition := rfl

/-- Even on a domain where every final state equals the entry state,
excluding a destination from the write permission prevents admission. -/
theorem same_value :
    let c := {spec with requires := fun s => spec.requires s ∧ ∀ j, s j = s src}
    Satisfies (constantContext []) c twice ∧
    (∀ s, c.requires s → (run twice s).final = s) ∧
    ¬ Satisfies (constantContext []) {c with modifies := fun _ j => j = dst} twice := by
  intro c
  have ok : Satisfies (constantContext []) spec twice := writer.valid
  refine ⟨?_,?_,?_⟩
  · exact {ok with
      domain := ⟨fun _ => 0,fun _ => by decide +revert,fun _ => rfl⟩
      valid := fun s h => ok.valid s h.1
      ensures := fun s h => ok.ensures s h.1
      modifies := fun s h => ok.modifies s h.1
      history := fun s h => ok.history s h.1
      extensions := by intro _ h; cases h }
  · rintro s ⟨_,eq⟩
    funext j
    change Copy.updated _ middle dst (Copy.updated _ src middle s) j = s j
    unfold Copy.updated
    split <;> split <;> exact (eq _).trans (eq _).symm
  · intro h
    obtain ⟨s,hs⟩ := h.domain
    exact (by decide : middle ≠ dst) (h.modifies s hs middle (.head _))

end Example
end TestContractCore
