import LeanC.Native.ExpressionResources

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (Z)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps

theorem events_append (xs ys : History) : events (xs ++ ys) = Eapp (events xs) (events ys) := by
  induction xs with
  | nil => rfl
  | cons x xs ih =>
    rw [List.cons_append, events, events, ih, CompCert4Lean.Common.Events.Eapp_assoc]

variable {Rs : List Type} {rules : Rules Rs} {tick left right : RStore Rs}
  {size : Nat} {xi : ExternalCalls} {ge : genv} {s t : state}

/-- A bound for a single silent step with unchanged memory. The hypothesis
allows an extension to charge for sequencing too. -/
def Tick (rules : Rules Rs) (cost : RStore Rs) (size : Nat) : Prop :=
  ∀ s t, memoryOf t = memoryOf s → rules.Holds cost size s [(E0,t)] t

theorem standard_tick (size : Nat) : Tick standard pureCosts size := by
  intro s t same
  apply standard_iff.mpr
  refine ⟨Nat.le_refl _, ?_, by rw [same]; exact Extra.same _⟩
  intro x hx
  rw [List.mem_singleton.mp hx]
  exact same.symm ▸ Extra.same (memoryOf t)

theorem Tick.prependRecorded {P : History → state → Prop} (unit : Tick rules tick size)
    (step : ∀ tr u, step1 xi ge s tr u ↔ tr = E0 ∧ u = t)
    (same : memoryOf t = memoryOf s)
    (rest : rules.Guarantees right size xi ge t (fun ys => P ((E0,t)::ys))) :
    rules.Guarantees (rules.seq tick right) size xi ge s P := by
  refine .step ⟨_, _, (step _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr u actual
  obtain ⟨rfl,rfl⟩ := (step _ _).mp actual
  exact Total.weaken rest fun _ _ h => ⟨h.1, Rules.seq_sound (unit s u same) h.2⟩

theorem Tick.prepend {P : trace → state → Prop} (unit : Tick rules tick size)
    (step : ∀ tr u, step1 xi ge s tr u ↔ tr = E0 ∧ u = t)
    (same : memoryOf t = memoryOf s)
    (rest : rules.Guarantees right size xi ge t (fun ys last => P (events ys) last)) :
    rules.Guarantees (rules.seq tick right) size xi ge s (fun xs last => P (events xs) last) := by
  exact unit.prependRecorded (P := fun xs => P (events xs)) step same rest

abbrev Post := trace → temp_env → mem → Prop

/-- Keep the complete execution when a client observes internal steps. -/
def ExecutesRecorded (rules : Rules Rs) (costs : RStore Rs) (size : Nat)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (le : temp_env) (m : mem)
    (code : statement) (post : History → temp_env → mem → Prop) : Prop :=
  rules.Guarantees costs size xi ge (.State fn code k e le m) fun xs last =>
    ∃ le' m', last = .State fn .Sskip k e le' m' ∧ post xs le' m'

/-- Every execution of the operand must reach its own continuation.
The postcondition exposes results, observable events and the new memory. -/
def Executes (rules : Rules Rs) (costs : RStore Rs) (size : Nat)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (le : temp_env) (m : mem)
    (code : statement) (post : Post) : Prop :=
  rules.Guarantees costs size xi ge (.State fn code k e le m) fun xs last =>
    ∃ le' m', last = .State fn .Sskip k e le' m' ∧ post (events xs) le' m'

def sequenceCost (rules : Rules Rs) (tick a b : RStore Rs) :=
  rules.seq tick (rules.seq a (rules.seq tick b))

variable {fn : function} {k : cont} {e : env} {le : temp_env} {m : mem}
  {p q : statement} {P Q : Post}

/-- Compose arbitrary operand code, accounting for Clight's entry into
Ssequence and the transition from Sskip to the second statement. -/
theorem ExecutesRecorded.seq {before after : History → temp_env → mem → Prop}
    (unit : Tick rules tick size)
    (first : ExecutesRecorded rules left size xi ge fn (.Kseq q k) e le m p before)
    (second : ∀ xs le' m', before xs le' m' →
      ExecutesRecorded rules right size xi ge fn k e le' m' q
        (fun ys => after ((E0,.State fn p (.Kseq q k) e le m) ::
          (xs ++ (E0,.State fn q k e le' m') :: ys)))) :
    ExecutesRecorded rules (sequenceCost rules tick left right) size xi ge fn k e le m (.Ssequence p q) after := by
  have enter : ∀ tr u, step1 xi ge (.State fn (.Ssequence p q) k e le m) tr u ↔
      tr = E0 ∧ u = .State fn p (.Kseq q k) e le m := by
    intro tr u
    constructor
    · intro h
      cases h with
      | step_seq => exact ⟨rfl, rfl⟩
      | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
    · rintro ⟨rfl,rfl⟩; exact .step_seq _ _ _ _ _ _ _
  let finish := fun tr last => ∃ le' m', last = state.State fn .Sskip k e le' m' ∧ after tr le' m'
  apply Tick.prependRecorded (P := finish) unit enter rfl
  refine Rules.compose first ?_
  rintro xs _ ⟨le', m', rfl, h⟩
  have resume : ∀ tr u, step1 xi ge (.State fn .Sskip (.Kseq q k) e le' m') tr u ↔
      tr = E0 ∧ u = .State fn q k e le' m' := by
    intro tr u
    constructor
    · intro run
      cases run with
      | step_skip_seq => exact ⟨rfl, rfl⟩
      | step_skip_call _ _ _ _ _ _ call _ => cases call
    · rintro ⟨rfl,rfl⟩; exact .step_skip_seq _ _ _ _ _ _
  apply Tick.prependRecorded unit resume rfl
  exact second xs le' m' h

theorem Executes.seq (unit : Tick rules tick size)
    (first : Executes rules left size xi ge fn (.Kseq q k) e le m p P)
    (second : ∀ tr le' m', P tr le' m' →
      Executes rules right size xi ge fn k e le' m' q
        (fun tr' => Q (Eapp tr tr'))) :
    Executes rules (sequenceCost rules tick left right) size xi ge fn k e le m (.Ssequence p q) Q := by
  apply ExecutesRecorded.seq (before := fun xs => P (events xs))
    (after := fun xs => Q (events xs)) unit first
  intro xs le' m' valid
  simp only [events,events_append]
  exact second _ _ _ valid

/-- An assignment of a pure result is the last operation in a binary
lowering. A resource extension can charge for the actual operation here. -/
theorem ExecutesRecorded.set {after : History → temp_env → mem → Prop}
    {code : expr} {dst : ident} {v : val}
    (eval : ExactValue ge e le m code v)
    (charge : rules.Holds right size (.State fn (.Sset dst code) k e le m)
      [(E0,.State fn .Sskip k e (PTree.set dst v le) m)] (.State fn .Sskip k e (PTree.set dst v le) m))
    (post : after [(E0,.State fn .Sskip k e (PTree.set dst v le) m)] (PTree.set dst v le) m) :
    ExecutesRecorded rules right size xi ge fn k e le m (.Sset dst code) after := by
  have step := eval.step_set xi fn dst k
  refine .step ⟨_, _, (step _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr next actual
  obtain ⟨rfl, eq⟩ := (step _ _).mp actual
  subst next
  exact .done ⟨⟨_, _, rfl, post⟩, charge⟩

theorem Executes.set {code : expr} {dst : ident} {v : val}
    (eval : ExactValue ge e le m code v)
    (charge : rules.Holds right size (.State fn (.Sset dst code) k e le m)
      [(E0,.State fn .Sskip k e (PTree.set dst v le) m)] (.State fn .Sskip k e (PTree.set dst v le) m))
    (post : Q E0 (PTree.set dst v le) m) :
    Executes rules right size xi ge fn k e le m (.Sset dst code) Q := by
  exact ExecutesRecorded.set (after := fun xs => Q (events xs)) eval charge post

def binaryCost (rules : Rules Rs) (tick left right operation : RStore Rs) :=
  sequenceCost rules tick left (sequenceCost rules tick right operation)

/-- The two operand computations may contain arbitrary calls. Each proof
must cover its actual continuation. Their results must both be available
when the final Clight operator runs. -/
theorem Executes.binaryAfter {Q : trace → temp_env → mem → Post}
    {op : Cop.binary_operation} {a b : expr} {ty : Ctypes.type}
    {dst : ident} {operation : RStore Rs} {out : Post}
    (unit : Tick rules tick size)
    (first : Executes rules left size xi ge fn
      (.Kseq (.Ssequence q (.Sset dst (.Ebinop op a b ty))) k) e le m p P)
    (second : ∀ tr le₁ m₁, P tr le₁ m₁ →
      Executes rules right size xi ge fn (.Kseq (.Sset dst (.Ebinop op a b ty)) k) e le₁ m₁ q (Q tr le₁ m₁))
    (combine : ∀ tr le₁ m₁ tr' le₂ m₂, P tr le₁ m₁ → Q tr le₁ m₁ tr' le₂ m₂ →
      ∃ x y z, ExactValue ge e le₂ m₂ a x ∧ ExactValue ge e le₂ m₂ b y ∧
        Cop.sem_binary_operation ge.genv_cenv op x (typeof a) y (typeof b) m₂ = some z ∧
        out (Eapp tr tr') (PTree.set dst z le₂) m₂ ∧
        let last := state.State fn .Sskip k e (PTree.set dst z le₂) m₂
        rules.Holds operation size (.State fn (.Sset dst (.Ebinop op a b ty)) k e le₂ m₂)
          [(E0,last)] last) :
    Executes rules (binaryCost rules tick left right operation) size xi ge fn k e le m
      (.Ssequence p (.Ssequence q (.Sset dst (.Ebinop op a b ty)))) out := by
  apply Executes.seq unit first
  intro tr le₁ m₁ h
  apply Executes.seq unit (second _ _ _ h)
  intro tr' le₂ m₂ h'
  obtain ⟨x,y,z,ha,hb,ok,result,bound⟩ := combine _ _ _ _ _ _ h h'
  apply Executes.set (binary_exact ty ha hb ok) bound
  rw [CompCert4Lean.Common.Events.E0_right]
  exact result

theorem Executes.binary {op : Cop.binary_operation} {a b : expr} {ty : Ctypes.type}
    {dst : ident} {operation : RStore Rs} {out : Post}
    (unit : Tick rules tick size)
    (first : Executes rules left size xi ge fn
      (.Kseq (.Ssequence q (.Sset dst (.Ebinop op a b ty))) k) e le m p P)
    (second : ∀ tr le₁ m₁, P tr le₁ m₁ →
      Executes rules right size xi ge fn (.Kseq (.Sset dst (.Ebinop op a b ty)) k) e le₁ m₁ q Q)
    (combine : ∀ tr le₁ m₁ tr' le₂ m₂, P tr le₁ m₁ → Q tr' le₂ m₂ →
      ∃ x y z, ExactValue ge e le₂ m₂ a x ∧ ExactValue ge e le₂ m₂ b y ∧
        Cop.sem_binary_operation ge.genv_cenv op x (typeof a) y (typeof b) m₂ = some z ∧
        out (Eapp tr tr') (PTree.set dst z le₂) m₂ ∧
        let last := state.State fn .Sskip k e (PTree.set dst z le₂) m₂
        rules.Holds operation size (.State fn (.Sset dst (.Ebinop op a b ty)) k e le₂ m₂)
          [(E0,last)] last) :
    Executes rules (binaryCost rules tick left right operation) size xi ge fn k e le m
      (.Ssequence p (.Ssequence q (.Sset dst (.Ebinop op a b ty)))) out :=
  Executes.binaryAfter (Q := fun _ _ _ => Q) unit first second combine

/-- Two sequencing nodes take four steps. The operator's final assignment
takes one. Each operand's input-dependent step bound is preserved. -/
theorem binary_steps (l r : StepCost) (lp lr rp rr : CellCost) (size : Nat) :
    (RStore.get (binaryCost standard pureCosts (costs l lp lr) (costs r rp rr) pureCosts)
      .head).val size = l.val size + r.val size + 5 := by
  change 1 + (l.val size + (1 + (1 + (r.val size + (1 + 1))))) = _
  omega

theorem binary_storage (l r : StepCost) (lp lr rp rr : CellCost) (size : Nat) :
    let usage := RStore.get (binaryCost standard pureCosts (costs l lp lr) (costs r rp rr) pureCosts)
      (.tail .head)
    usage.peak.val size = max (lp.val size) (lr.val size + max (rp.val size) (rr.val size)) ∧
    usage.retained.val size = lr.val size + rr.val size := by
  change max 0 (0 + max (lp.val size) (lr.val size + max 0 (0 + max 0 (0 +
    max (rp.val size) (rr.val size + max 0 (0 + 0)))))) = _ ∧
    0 + (lr.val size + (0 + (0 + (rr.val size + (0 + 0))))) = _
  simp

end LeanC.Native.Resource
