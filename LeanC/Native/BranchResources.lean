import LeanC.Native.CertifiedExpression

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {Rs : List Type} {extras : Rules Rs}
    {guardCost yesCost noCost : RStore Rs}
    {y n : RStore [StepCost, Storage]}
    {size : Nat} {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {post : Post}
    {yes no : statement} {Γ : Type u} [CContext Γ] {sz : CIntSize} {sg : Bool}
    {g : CExpr Γ (CIntType sz sg)} {p : Control g} {b : IntegerBindings} {x : Int} {tests : Nat}

/-- A pure integer test followed by one of two computations. The guard
may itself short-circuit. Only its selected result is tested. -/
def branchCode (p : Control g) (yes no : statement) :=
  p.emit (fun v => .Sifthenelse v yes no)

theorem branch_steps (run : Control.EvalIn b p x tests) (init : IntegerMatches b le)
    (yes no : statement) (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (m : mem) :
    Silent xi ge (tests+1) (.State fn (branchCode p yes no) k e le m)
      (.State fn (if x ≠ 0 then yes else no) k e le m) := by
  obtain ⟨v, ty, eval, prefixSteps⟩ :=
    Control.selected run init (fun v => .Sifthenelse v yes no) xi ge fn k e m
  exact Control.join prefixSteps (.next (eval.step_if ty run.range xi fn yes no k) rfl (.done _))

/-- The last guard transition is the decision. The chosen arm may have
arbitrary effects, including allocations that survive the expression. -/
def selectedBounds (limit : Nat) (y n : RStore [StepCost, Storage]) :=
  costs ⟨fun i => limit + max ((y.get .head).val i) ((n.get .head).val i)⟩
    ⟨fun i => max ((y.get (.tail .head)).peak.val i) ((n.get (.tail .head)).peak.val i)⟩
    ⟨fun i => max ((y.get (.tail .head)).retained.val i) ((n.get (.tail .head)).retained.val i)⟩

def branchBounds (p : Control g) := selectedBounds (maxTests p + 1)

def branchExtras (rules : Rules Rs) (guardCost yesCost noCost : RStore Rs) :=
  rules.seq guardCost (rules.join yesCost noCost)

private theorem arm {s : state} {P : History → state → Prop}
    (h : (required extras).Guarantees (withExtras y yesCost) size xi ge s P ∨
         (required extras).Guarantees (withExtras n noCost) size xi ge s P) :
    Total xi ge s fun xs last => P xs last ∧
      Budget s xs last (max ((y.get .head).val size) ((n.get .head).val size))
        (max ((y.get (.tail .head)).peak.val size) ((n.get (.tail .head)).peak.val size))
        (max ((y.get (.tail .head)).retained.val size) ((n.get (.tail .head)).retained.val size)) ∧
      extras.Holds (extras.join yesCost noCost) size s xs last := by
  rcases h with a|a
  · apply Total.weaken a
    rintro xs last ⟨result, time, space, more⟩
    have bound : Budget s xs last ((y.get .head).val size)
        ((y.get (.tail .head)).peak.val size) ((y.get (.tail .head)).retained.val size) :=
      ⟨time, space.space, space.exit⟩
    exact ⟨result, bound.relax (Nat.le_max_left _ _) (Nat.le_max_left _ _) (Nat.le_max_left _ _),
      Rules.join_sound (.inl more)⟩
  · apply Total.weaken a
    rintro xs last ⟨result, time, space, more⟩
    have bound : Budget s xs last ((n.get .head).val size)
        ((n.get (.tail .head)).peak.val size) ((n.get (.tail .head)).retained.val size) :=
      ⟨time, space.space, space.exit⟩
    exact ⟨result, bound.relax (Nat.le_max_right _ _) (Nat.le_max_right _ _) (Nat.le_max_right _ _),
      Rules.join_sound (.inr more)⟩

/-- No precondition on the skipped arm. The executed arm starts in the
original memory and receives the original continuation. -/
theorem Executes.selected {code : statement} {limit : Nat} [support : SupportsPure extras guardCost]
    (steps : Silent xi ge tests (.State fn code k e le m)
      (.State fn (if x ≠ 0 then yes else no) k e le m)) (within : tests ≤ limit)
    (left : x ≠ 0 → Executes (required extras) (withExtras y yesCost) size xi ge fn k e le m yes post)
    (right : x = 0 → Executes (required extras) (withExtras n noCost) size xi ge fn k e le m no post) :
    Executes (required extras)
      (withExtras (selectedBounds limit y n) (branchExtras extras guardCost yesCost noCost))
      size xi ge fn k e le m code post := by
  apply (pure_steps steps).record.thenDo
  rintro xs mid ⟨actual, first⟩
  have ext := support.sound size actual ⟨_,_,first⟩
  obtain rfl := first.result
  let P : History → state → Prop := fun ys last =>
    ∃ le' m', last = .State fn .Sskip k e le' m' ∧ post (events ys) le' m'
  apply Total.weaken (arm (P := P) (s := .State fn (if x ≠ 0 then yes else no) k e le m)
    (y := y) (n := n) (extras := extras) (yesCost := yesCost) (noCost := noCost)
    (size := size) (by
      split
      · exact .inl (left ‹_›)
      · exact .inr (right (Decidable.of_not_not ‹_›))))
  rintro ys last ⟨out, bound, more⟩
  have budget := first.budget.seq bound
  rw [Nat.zero_add, Nat.zero_max, Nat.zero_add] at budget
  refine ⟨?_, Nat.le_trans budget.time (Nat.add_le_add within (Nat.le_refl _)),
    ⟨Nat.le_refl _, budget.space, budget.exit⟩, Rules.seq_sound ext more⟩
  dsimp only
  rw [events_append, first.silent]
  exact out

theorem Executes.branch [SupportsPure extras guardCost]
    (run : Control.EvalIn b p x tests) (init : IntegerMatches b le)
    (left : x ≠ 0 → Executes (required extras) (withExtras y yesCost) size xi ge fn k e le m yes post)
    (right : x = 0 → Executes (required extras) (withExtras n noCost) size xi ge fn k e le m no post) :
    Executes (required extras)
      (withExtras (branchBounds p y n) (branchExtras extras guardCost yesCost noCost))
      size xi ge fn k e le m (branchCode p yes no) post := by
  exact Executes.selected (branch_steps run init yes no xi ge fn k e m)
    (Nat.succ_le_succ (maxTests_sound run)) left right

def skipBounds := costs CResource.zero CResource.zero CResource.zero

/-- A branch may hand control straight to the continuation. -/
theorem Executes.skip [support : SupportsPure extras guardCost] (finish : post E0 le m) :
    Executes (required extras) (withExtras skipBounds guardCost) size xi ge fn k e le m .Sskip post := by
  let s := state.State fn .Sskip k e le m
  have pure : Pure s 0 s [] s := ⟨rfl,rfl,rfl,by simp, Nat.le_refl _,by simp,Extra.same _⟩
  exact .done ⟨⟨le,m,rfl,finish⟩, pure.budget.time,
    ⟨Nat.le_refl _, pure.budget.space, pure.budget.exit⟩,
    support.sound (xi := xi) (ge := ge) (s := s) (xs := []) (last := s) size rfl ⟨_,_,pure⟩⟩

end LeanC.Native.Resource
