import LeanC.Native.BoundedScan

/-! A counted loop over an admitted body. The invariant refers to the
current memory, the other temporaries and all events emitted so far.
The cursor advances only after the body has completed. -/
namespace LeanC.Native.Iteration
open LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Heap.Copy (remaining counter_value)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (trace E0 Eapp Eapp_assoc)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def body (slot : ident) (extent : expr) (op : statement) : statement :=
  .Sifthenelse (Scan.guard slot extent) op .Sbreak

def loop (slot : ident) (extent : expr) (op : statement) : statement :=
  .Sloop (body slot extent op) (Scan.advance slot)

def code (slot : ident) (extent : expr) (op : statement) : statement :=
  .Ssequence (.Sset slot (integerLiteral .u64 0)) (loop slot extent op)

variable {rs : List Type}

/-- A failed guard takes three transitions including the break. Each
successful guard takes two transitions before and three after the body. -/
def repeatCost (rules : Rules rs) (tick step : RStore rs) : Nat → RStore rs
  | 0 => rules.seq tick (rules.seq tick tick)
  | n+1 => rules.seq tick (rules.seq tick (rules.seq step
      (rules.seq tick (rules.seq tick (rules.seq tick (repeatCost rules tick step n))))))

def cost (rules : Rules rs) (tick step : RStore rs) (n : Nat) :=
  sequenceCost rules tick tick (repeatCost rules tick step n)

variable {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont} {e : env}
    {le : temp_env} {m : mem} {slot : ident} {extent : expr} {op : statement}
    {rules : Rules rs} {tick step : RStore rs} {n size : Nat}
    {inv : Nat → trace → temp_env → mem → Prop}

/-- Every body execution must reach its continuation with the current
cursor intact. The body may write memory and other temporaries. -/
def Step (rules : Rules rs) (step : RStore rs) (size n : Nat) (xi : ExternalCalls)
    (ge : genv) (fn : function) (e : env) (slot : ident) (op : statement)
    (inv : Nat → trace → temp_env → mem → Prop) :=
  ∀ (i : Fin n) tr le m, inv i.val tr le m → ∀ k,
    Executes rules step size xi ge fn k e (remaining le slot i.val) m op
      (fun more out after => ∃ next,
        out = remaining next slot i.val ∧ inv (i.val+1) (Eapp tr more) next after)

variable {α : Type} {observe : History → List α → Prop} {event : Fin n → α}

/-- Every completed body reports one observation from the actual states.
The first state is included so a single transition also exposes its
executed statement. -/
def StepRecorded (rules : Rules rs) (step : RStore rs) (size n : Nat) (xi : ExternalCalls)
    (ge : genv) (fn : function) (e : env) (slot : ident) (op : statement)
    (inv : Nat → trace → temp_env → mem → Prop)
    (observe : History → List α → Prop) (event : Fin n → α) :=
  ∀ (i : Fin n) tr le m, inv i.val tr le m → ∀ k,
    ExecutesRecorded rules step size xi ge fn k e (remaining le slot i.val) m op
      (fun xs out after => (∃ next,
        out = remaining next slot i.val ∧ inv (i.val+1) (Eapp tr (events xs)) next after) ∧
        observe ((E0,.State fn op k e (remaining le slot i.val) m)::xs) [event i])

private theorem walk (unit : Tick rules tick size) (fits : InRange .u64 n)
    (extTy : typeof extent = intType .u64)
    (ext : ∀ i, i ≤ n → ∀ tr l w, inv i tr l w →
      ExactValue ge e (remaining l slot i) w extent (intValue .u64 n))
    (quiet : ∀ f s c env l w, (∀ a b, s ≠ statement.Sassign a b) →
      observe [(E0,.State f s c env l w)] [])
    (append : ∀ {xs ys as bs}, observe xs as → observe ys bs → observe (xs ++ ys) (as ++ bs))
    (advance : StepRecorded rules step size n xi ge fn e slot op inv observe event)
    (left i : Nat) (count : i + left = n) (tr : trace) (start : inv i tr le m) :
    ExecutesRecorded rules (repeatCost rules tick step left) size xi ge fn k e
      (remaining le slot i) m (loop slot extent op)
      (fun xs out after => (∃ next, out = remaining next slot n ∧
        inv n (Eapp tr (events xs)) next after) ∧ observe xs ((List.ofFn event).drop i)) := by
  induction left generalizing i tr le m with
  | zero =>
    have eq : i = n := count
    subst i
    have flag := Scan.guard_value fits (Nat.le_refl n) rfl (counter_value ge e le m slot n)
      extTy (ext n (Nat.le_refl n) tr le m start)
    rw [ite_eq_right (Nat.lt_irrefl n)] at flag
    rw [repeatCost]
    unfold ExecutesRecorded
    apply Tick.prependRecorded unit (Heap.Copy.enter _ _ _ _ _ _ _ _ _) rfl
    apply Tick.prependRecorded unit (flag.step_if rfl (by decide) _ _ _ _ _) rfl
    refine .step ⟨_,_,.step_break_loop1 _ _ _ _ _ _ _⟩ ?_
    intro a last edge
    cases edge with
    | step_break_loop1 =>
      refine .done ⟨⟨_,_,rfl,⟨le,rfl,?_⟩,?_⟩,unit _ _ rfl⟩
      · change inv n (Eapp tr E0) le m
        rw [CompCert4Lean.Common.Events.E0_right]
        exact start
      · rw [List.drop_of_length_le (by simp)]
        exact append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
          (append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
            (quiet _ _ _ _ _ _ (by intro a b h; cases h)))
    | step_skip_or_continue_loop1 => simp_all
  | succ left ih =>
    have lt : i < n := by omega
    have flag := Scan.guard_value fits (Nat.le_of_lt lt) rfl (counter_value ge e le m slot i)
      extTy (ext i (Nat.le_of_lt lt) tr le m start)
    rw [ite_eq_left lt] at flag
    rw [repeatCost]
    unfold ExecutesRecorded
    apply Tick.prependRecorded unit (Heap.Copy.enter _ _ _ _ _ _ _ _ _) rfl
    apply Tick.prependRecorded unit (flag.step_if rfl (by decide) _ _ _ _ _) rfl
    apply Rules.compose (advance ⟨i,lt⟩ tr le m start _)
    rintro xs _ ⟨_,after,rfl,⟨next,rfl,ok⟩,seen⟩
    apply Tick.prependRecorded unit (Heap.Copy.advance_step _ _ _ _ _ _ _ _ _) rfl
    apply Tick.prependRecorded unit
      ((Scan.next_value fits lt rfl (counter_value ge e next after slot i)).step_set xi fn slot _) rfl
    apply Tick.prependRecorded unit (Heap.Copy.repeat_step _ _ _ _ _ _ _ _ _) rfl
    unfold remaining
    erw [PTree.set2]
    apply Total.weaken (ih (i+1) (by omega) _ ok)
    rintro ys _ ⟨⟨out,final,rfl,⟨last,eq,done⟩,tail⟩,bound⟩
    refine ⟨⟨out,final,rfl,⟨last,eq,?_⟩,?_⟩,bound⟩
    · simp only [events,events_append,← Eapp_assoc _ _ _,CompCert4Lean.Common.Events.E0_right _]
      exact done
    · rw [List.drop_eq_getElem_cons (by simpa using lt : i < (List.ofFn event).length),
        List.getElem_ofFn]
      exact append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
        (append seen (append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
          (append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
            (append (quiet _ _ _ _ _ _ (by intro a b h; cases h)) tail))))

/-- Carry an observation through the same loop proof as the resource
laws. In particular, stores are internal transitions even when the
externally visible trace is empty. -/
theorem runRecorded (unit : Tick rules tick size) (fits : InRange .u64 n)
    (extTy : typeof extent = intType .u64)
    (ext : ∀ i, i ≤ n → ∀ tr l w, inv i tr l w →
      ExactValue ge e (remaining l slot i) w extent (intValue .u64 n))
    (quiet : ∀ f s c env l w, (∀ a b, s ≠ statement.Sassign a b) →
      observe [(E0,.State f s c env l w)] [])
    (append : ∀ {xs ys as bs}, observe xs as → observe ys bs → observe (xs ++ ys) (as ++ bs))
    (advance : StepRecorded rules step size n xi ge fn e slot op inv observe event)
    (start : inv 0 E0 le m) :
    ExecutesRecorded rules (cost rules tick step n) size xi ge fn k e le m (code slot extent op)
      (fun xs out after => (∃ next, out = remaining next slot n ∧ inv n (events xs) next after) ∧
        observe xs (List.ofFn event)) := by
  apply ExecutesRecorded.seq (before := fun xs out after =>
    xs = [(E0,.State fn .Sskip (.Kseq (loop slot extent op) k) e (remaining le slot 0) m)] ∧
    out = remaining le slot 0 ∧ after = m)
    unit (ExecutesRecorded.set (integerLiteral_exact .u64 0) (unit _ _ rfl) ⟨rfl,rfl,rfl⟩)
  rintro _ _ _ ⟨rfl,rfl,rfl⟩
  apply Total.weaken (walk (k := k) unit fits extTy ext quiet append advance n 0 (Nat.zero_add n) E0 start)
  rintro xs _ ⟨⟨out,after,rfl,done,seen⟩,bound⟩
  refine ⟨⟨out,after,rfl,done,?_⟩,bound⟩
  exact append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
    (append (quiet _ _ _ _ _ _ (by intro a b h; cases h))
      (append (quiet _ _ _ _ _ _ (by intro a b h; cases h)) seen))

/-- The bound is for the entire initialized statement. The resource laws
are parameters, so extensions also cover the loop-control transitions. -/
theorem runWith (unit : Tick rules tick size) (fits : InRange .u64 n)
    (extTy : typeof extent = intType .u64)
    (ext : ∀ i, i ≤ n → ∀ tr l w, inv i tr l w →
      ExactValue ge e (remaining l slot i) w extent (intValue .u64 n))
    (advance : Step rules step size n xi ge fn e slot op inv)
    (start : inv 0 E0 le m) :
    Executes rules (cost rules tick step n) size xi ge fn k e le m (code slot extent op)
      (fun tr out after => ∃ next, out = remaining next slot n ∧ inv n tr next after) := by
  have body : StepRecorded rules step size n xi ge fn e slot op inv
      (fun _ _ => True) (fun _ => ()) := by
    intro i tr l w initial c
    apply Total.weaken (advance i tr l w initial c)
    rintro xs _ ⟨⟨out,after,rfl,done⟩,bound⟩
    exact ⟨⟨out,after,rfl,done,trivial⟩,bound⟩
  apply Total.weaken (runRecorded (k := k) unit fits extTy ext
    (fun _ _ _ _ _ _ _ => trivial) (fun _ _ => trivial) body start)
  rintro xs _ ⟨⟨out,after,rfl,done,_⟩,bound⟩
  exact ⟨⟨out,after,rfl,done⟩,bound⟩

private theorem seq_standard (t u : StepCost) (a b : CellCost) :
    standard.seq (costs t a CResource.zero) (costs u b CResource.zero) =
      costs ⟨fun n => t.val n + u.val n⟩ ⟨fun n => max (a.val n) (b.val n)⟩ CResource.zero := by
  change costs ⟨fun n => t.val n + u.val n⟩
    ⟨fun n => max (a.val n) (0 + b.val n)⟩ CResource.zero = _
  simp only [Nat.zero_add]

private theorem seq_unit (t : StepCost) (a : CellCost) :
    standard.seq pureCosts (costs t a CResource.zero) =
      costs ⟨fun n => 1 + t.val n⟩ a CResource.zero := by
  change costs ⟨fun n => 1 + t.val n⟩ ⟨fun n => max 0 (0 + a.val n)⟩ CResource.zero = _
  simp only [Nat.zero_add,Nat.zero_max]

private theorem repeat_standard (t : StepCost) (peak : CellCost) (count : Nat) :
    repeatCost standard pureCosts (costs t peak CResource.zero) count =
      costs ⟨fun n => count * (t.val n + 5) + 3⟩
        ⟨fun n => if count = 0 then 0 else peak.val n⟩ CResource.zero := by
  induction count with
  | zero =>
    simp only [Nat.zero_mul]
    rfl
  | succ count ih =>
    rw [repeatCost,ih,seq_unit,seq_unit,seq_unit,seq_standard,seq_unit,seq_unit]
    congr 2
    · funext n
      dsimp
      rw [Nat.succ_mul]
      omega
    · funext n
      dsimp
      split <;> simp

/-- Standard transition and live storage bounds. An empty iteration takes
six control transitions and never enters the body. -/
def bounds (t : StepCost) (peak : CellCost) :=
  costs ⟨fun n => n * (t.val n + 5) + 6⟩
    ⟨fun n => if n = 0 then 0 else peak.val n⟩ CResource.zero

theorem cost_standard (t : StepCost) (peak : CellCost) (count : Nat) :
    cost standard pureCosts (costs t peak CResource.zero) count =
      costs ⟨fun n => count * (t.val n + 5) + 6⟩
        ⟨fun n => if count = 0 then 0 else peak.val n⟩ CResource.zero := by
  unfold cost sequenceCost
  rw [repeat_standard,seq_unit,seq_unit,seq_unit]
  congr 2
  funext n
  dsimp
  omega

/-- A silent iteration whose body releases its extra storage before
the next guard. Neither its initial nor its final memory is fixed. -/
theorem run {stateInv : Nat → temp_env → mem → Prop} {t : StepCost} {peak : CellCost}
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (ext : ∀ i, i ≤ n → ∀ l w, stateInv i l w →
      ExactValue ge e (remaining l slot i) w extent (intValue .u64 n))
    (advance : ∀ i : Fin n, ∀ l w, stateInv i.val l w → ∀ k,
      Executes standard (costs t peak CResource.zero) n xi ge fn k e (remaining l slot i.val) w op
        (fun more out after => more = E0 ∧ ∃ next,
          out = remaining next slot i.val ∧ stateInv (i.val+1) next after))
    (start : stateInv 0 le m) :
    Executes standard (bounds t peak) n xi ge fn k e le m (code slot extent op)
      (fun tr out after => tr = E0 ∧ ∃ next, out = remaining next slot n ∧ stateInv n next after) := by
  let I := fun i tr l w => tr = E0 ∧ stateInv i l w
  have step : Step standard (costs t peak CResource.zero) n n xi ge fn e slot op I := by
    rintro i _ l w ⟨rfl,ok⟩ k
    apply Total.weaken (advance i l w ok k)
    rintro _ _ ⟨⟨out,after,rfl,silent,next,eq,done⟩,bound⟩
    exact ⟨⟨out,after,rfl,next,eq,silent,done⟩,bound⟩
  have h := runWith (k := k) (standard_tick n) fits extTy
    (fun i hi _ l w ok => ext i hi l w ok.2) step ⟨rfl,start⟩
  rw [cost_standard] at h
  apply Total.weaken h
  rintro _ _ ⟨⟨out,after,rfl,next,eq,silent,done⟩,bound⟩
  refine ⟨⟨out,after,rfl,silent,next,eq,done⟩, standard_iff.mpr ?_⟩
  exact standard_iff.mp bound

end LeanC.Native.Iteration
