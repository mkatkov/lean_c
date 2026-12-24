import LeanC.Contract.IterationCost

/-! Each counted step receives the preceding post-state. An event can
itself represent a whole body trace. The index is evidence of progress. -/
namespace LeanC.Contracts.Iteration

variable {n : Nat} {S E L : Type} {body : Behavior (Fin n) Unit S E}

/-- The actual executions, without any assumed postcondition. -/
inductive Steps (body : Behavior (Fin n) Unit S E) : Nat → S → S → List E → Prop
  | done (w : S) : Steps body n w w []
  | step (i : Fin n) {w mid final : S} {e : E} {tail : List E}
      (run : body ⟨i,w,(),mid,e⟩) (rest : Steps body (i.val+1) mid final tail) :
      Steps body i.val w final (e :: tail)

def runs (entry : S → Prop) (body : Behavior (Fin n) Unit S E) :
    Behavior Unit Unit S (List E) := fun r =>
  entry r.initial ∧ Steps body 0 r.initial r.final r.history

def writes (write : E → L → Prop) (history : List E) (loc : L) :=
  ∃ e ∈ history, write e loc

variable {inv : Nat → S → Prop} {event : Fin n → E}
    {entry exit : S → Prop} {write : E → L → Prop} {footprint : L → Prop}
    {time : StepCost} {cells : CellCost}

/-- The invariant need not determine a unique memory. The event can
depend on the original input captured by the specification. -/
structure Advances (body : Behavior (Fin n) Unit S E) (inv : Nat → S → Prop)
    (event : Fin n → E) : Prop where
  progress : ∀ i : Fin n, ∀ w, inv i.val w → ∃ mid e, body ⟨i,w,(),mid,e⟩
  preserves : ∀ i : Fin n, ∀ w mid e, inv i.val w → body ⟨i,w,(),mid,e⟩ →
    inv (i.val+1) mid ∧ e = event i

/-- Restrict the local contract to reachable inputs. The loop executes
the original body, so preservation cannot be assumed by a later step. -/
def onInvariant (inv : Nat → S → Prop) (body : Behavior (Fin n) Unit S E) :
    Behavior (Fin n) Unit S E := fun r => inv r.input.val r.initial ∧ body r

theorem advancesOf {spec : Contract (Fin n) Unit S L E}
    (proved : Holds spec write (onInvariant inv body) time cells)
    (pre : ∀ i : Fin n, ∀ w, inv i.val w → spec.requires i w)
    (post : ∀ r : Run (Fin n) Unit S E, inv r.input.val r.initial →
      spec.ensures r.input r.initial r.result r.final →
      spec.history r → inv (r.input.val+1) r.final ∧ r.history = event r.input) :
    Advances body inv event := by
  constructor
  · intro i w before
    obtain ⟨⟨_,_,⟨⟩,mid,e⟩,run,rfl,rfl⟩ := proved.covers i w (pre _ _ before)
    exact ⟨mid,e,run.2⟩
  · intro i w mid e before run
    exact post _ before (proved.ensures _ ⟨before,run⟩) (proved.history _ ⟨before,run⟩)

theorem Advances.complete (step : Advances body inv event)
    (k : Nat) (le : k ≤ n) (w : S) (ok : inv k w) :
    ∃ final history, Steps body k w final history := by
  by_cases lt : k < n
  · let i : Fin n := ⟨k,lt⟩
    obtain ⟨mid,e,run⟩ := step.progress i w ok
    obtain ⟨final,history,tail⟩ := step.complete (k+1) lt mid (step.preserves i _ _ _ ok run).1
    exact ⟨_,_,.step i run tail⟩
  · have eq : k = n := by omega
    subst k
    exact ⟨_,_,.done w⟩
termination_by n-k

theorem Steps.post (step : Advances body inv event) {k : Nat} {w final : S} {history : List E}
    (path : Steps body k w final history) (ok : inv k w) :
    inv n final ∧ history = (List.ofFn event).drop k := by
  induction path with
  | done => exact ⟨ok,(List.drop_of_length_le (by simp)).symm⟩
  | step i run rest ih =>
    obtain ⟨next,rfl⟩ := step.preserves i _ _ _ ok run
    obtain ⟨last,trace⟩ := ih next
    refine ⟨last,?_⟩
    rw [List.drop_eq_getElem_cons (by simp : i.val < (List.ofFn event).length),
      List.getElem_ofFn,trace]

open IterationCost
variable {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    {dst : CExpr (ScopedDraft scope) α} {src : CExpr (ScopedDraft scope) β}
    {ctx : ScopedDraft scope}

def spec (entry exit : S → Prop) (footprint : L → Prop) (event : Fin n → E)
    (dst : CExpr (ScopedDraft scope) α) (src : CExpr (ScopedDraft scope) β) :
    Contract Unit Unit S L (List E) where
  requires _ := entry
  ensures _ _ _ := exit
  modifies _ _ := footprint
  history r := r.history = List.ofFn event
  time := (work dst src).val
  memory := (IterationCost.cells dst src).val

/-- A family supplies the assignment semantics at its own operands.
The body contract only has to cover the steps that can execute. -/
theorem construct {one : Contract (Fin n) Unit S L E} (paid : Admitted ctx dst src n)
    (checked : 0 < n → CContext.Satisfies ctx one write (onInvariant inv body)
      (bodyWork dst src) (bodyCells dst src) (dst.operationCharges (storeRhs src)))
    (pre : ∀ i : Fin n, ∀ w, inv i.val w → one.requires i w)
    (post : ∀ r : Run (Fin n) Unit S E, inv r.input.val r.initial →
      one.ensures r.input r.initial r.result r.final →
      one.history r → inv (r.input.val+1) r.final ∧ r.history = event r.input)
    (start : ∀ w, entry w → inv 0 w) (finish : ∀ w, inv n w → exit w)
    (frame : ∀ i j, write (event i) j → footprint j) :
    CContext.Satisfies ctx (spec entry exit footprint event dst src) (writes write)
      (runs entry body) (work dst src) (IterationCost.cells dst src) (charges dst src n) := by
  have step : Advances body inv event := by
    by_cases pos : 0 < n
    · exact advancesOf (checked pos).toHolds pre post
    · exact ⟨fun i => False.elim (pos (Nat.zero_lt_of_lt i.isLt)),
        fun i => False.elim (pos (Nat.zero_lt_of_lt i.isLt))⟩
  have all : ∀ r, runs entry body r → exit r.final ∧ r.history = List.ofFn event := by
    intro r actual
    obtain ⟨last,hist⟩ := actual.2.post step (start _ actual.1)
    exact ⟨finish _ last,by simpa using hist⟩
  refine ⟨⟨?_,fun _ h => h.1,fun _ h => (all _ h).1,?_,fun _ h => (all _ h).2,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [spec]⟩,paid.accepted,paid.additional⟩
  · intro u w ok
    obtain ⟨final,history,path⟩ := step.complete 0 (Nat.zero_le _) w (start _ ok)
    exact ⟨⟨u,w,(),final,history⟩,⟨ok,path⟩,rfl,rfl⟩
  · rintro r ok j ⟨e,member,written⟩
    rw [(all r ok).2,List.mem_ofFn] at member
    obtain ⟨i,rfl⟩ := member
    exact frame i j written

end LeanC.Contracts.Iteration
