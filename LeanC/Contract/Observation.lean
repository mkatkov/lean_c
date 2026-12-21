import LeanC.Contract

/-! Substitution for clients observing selected parts of stateful runs.
Coverage is essential for clauses that require an observation to occur. -/
namespace LeanC
namespace Contracts

variable {I O S L H V : Type} {c : Contract I O S L H} {writes : H → L → Prop}
  {runs : Behavior I O S H} {work : StepCost} {space : CellCost}

/-- The pointwise semantic clauses. Additional clauses can constrain
which of these runs occur together in one implementation. -/
def Contract.permits (c : Contract I O S L H) (writes : H → L → Prop) :
    Behavior I O S H := fun r =>
  c.requires r.input r.initial ∧ c.ensures r.input r.initial r.result r.final ∧
  (∀ j, writes r.history j → c.modifies r.input r.initial j) ∧ c.history r

theorem Holds.permitted (h : Holds c writes runs work space) :
    ∀ r, runs r → c.permits writes r :=
  fun r ok => ⟨h.allowed r ok,h.ensures r ok,h.modifies r ok,h.history r ok⟩

/-- Keep observations indexed by input and initial state. A caller
can choose the part of the result, final state and history it uses. -/
def observations (view : Run I O S H → V) (rs : Behavior I O S H) (i : I) (s : S) (v : V) :=
  ∃ r, rs r ∧ r.input = i ∧ r.initial = s ∧ view r = v

def Determines (rs : Behavior I O S H) (view : Run I O S H → V) :=
  ∀ r t, rs r → rs t →
    r.input = t.input → r.initial = t.initial → view r = view t

variable {view : Run I O S H → V}

/-- A subset covering the same entries realizes exactly the same
observations if each entry determines what the client sees. -/
theorem observations_eq_of {large : Behavior I O S H}
    (subset : ∀ r, runs r → large r)
    (covers : ∀ r, large r → ∃ t, runs t ∧ t.input = r.input ∧ t.initial = r.initial)
    (fixed : Determines large view) :
    observations view runs = observations view large := by
  funext i s v
  apply propext
  constructor
  · rintro ⟨r,hr,a,b,x⟩
    exact ⟨r,subset _ hr,a,b,x⟩
  · rintro ⟨r,hr,rfl,rfl,rfl⟩
    obtain ⟨t,ht,a,b⟩ := covers _ hr
    exact ⟨t,ht,a,b,fixed _ _ (subset _ ht) hr a b⟩

theorem observations_id_injective {rs : Behavior I O S H}
    (h : observations id runs = observations id rs) : runs = rs := by
  have same (u : Behavior I O S H) (r : Run I O S H) :
      observations id u r.input r.initial r ↔ u r := by
    refine ⟨?_,fun ok => ⟨_,ok,rfl,rfl,rfl⟩⟩
    rintro ⟨x,hx,_,_,eq⟩
    exact (show x = r from eq) ▸ hx
  funext r
  exact propext ((same runs r).symm.trans (by rw [h]; exact same rs r))

/-- Every implementation realizes exactly the permitted observations.
The hidden parts of its runs may be different, even for a fixed entry. -/
theorem Holds.observations_eq (h : Holds c writes runs work space)
    (fixed : Determines (c.permits writes) view) :
    observations view runs = observations view (c.permits writes) :=
  observations_eq_of h.permitted (fun _ pre => h.covers _ _ pre.1) fixed

/-- For a realized contract without extensions, determinacy is also
necessary for exact observations over *all* abstract behaviors satisfying
the six clauses. The restricted behavior in this proof need not have an
executable implementation. Extensions can rule out such a restriction. -/
theorem Holds.determines_iff (h : Holds c writes runs work space)
    (plain : c.extensions = []) (view : Run I O S H → V) :
    Determines (c.permits writes) view ↔
      ∀ rs, Holds c writes rs work space →
        observations view rs = observations view (c.permits writes) := by
  refine ⟨fun fixed _ k => k.observations_eq fixed,?_⟩
  intro all r t hr ht i s
  let only : Behavior I O S H := fun x =>
    c.permits writes x ∧ (x.input = r.input → x.initial = r.initial → x = r)
  have implements : Holds c writes only work space := by
    refine ⟨?_,fun _ hx => hx.1.1,fun _ hx => hx.1.2.1,fun _ hx => hx.1.2.2.1,
      fun _ hx => hx.1.2.2.2,h.bounds,by simp [plain]⟩
    intro j u pre
    by_cases same : j = r.input ∧ u = r.initial
    · exact ⟨r,⟨hr,fun _ _ => rfl⟩,same.1.symm,same.2.symm⟩
    obtain ⟨x,hx,a,b⟩ := h.covers _ _ pre
    exact ⟨x,⟨h.permitted _ hx,fun ia sb =>
      (same ⟨a.symm.trans ia,b.symm.trans sb⟩).elim⟩,a,b⟩
  have seen : observations view only r.input r.initial (view t) := by
    rw [all only implements]
    exact ⟨t,ht,i.symm,s.symm,rfl⟩
  obtain ⟨x,hx,a,b,e⟩ := seen
  exact (congrArg view (hx.2 a b).symm).trans e

end Contracts

open Contracts

/-- Check any clause depending only on the selected observations once
against the contract. Each substitution retains its own admission,
including every quantitative requirement already installed. -/
theorem CContext.Satisfies.extend_observations_iff
    {scope : List Type} {ctx : ScopedDraft scope}
    {I O S L H V : Type} {c : Contract I O S L H} {writes : H → L → Prop}
    {runs : Behavior I O S H} {work : StepCost} {space : CellCost} {charges : SourceCosts}
    {view : Run I O S H → V}
    (h : CContext.Satisfies ctx c writes runs work space charges)
    (fixed : Determines (c.permits writes) view) (q : (I → S → V → Prop) → Prop) :
    CContext.Satisfies ctx (c.extend (fun rs => q (observations view rs)))
      writes runs work space charges ↔ q (observations view (c.permits writes)) := by
  rw [CContext.satisfies_extend_iff, h.toHolds.observations_eq fixed]
  exact and_iff_right h

end LeanC
