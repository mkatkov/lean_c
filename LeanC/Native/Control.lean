import LeanC.Native.Steps
import LeanC.Native.Integer

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {Γ : Type u} [CContext Γ]

/-- Structural evidence for the original expression. Both branches must have
a lowering, even when one is undefined on the current input. -/
inductive Control : {sz : CIntSize} → {sg : Bool} → CExpr Γ (CIntType sz sg) → Type (u+1) where
  | leaf {a : CExpr Γ CInt32Type} (member : I32.Admitted a) : Control a
  | integer {kind : IntKind} (a : IntegerTerm Γ (.fixed kind)) : Control a.expr
  | cast (dst : IntKind) {sz sg} {a : CExpr Γ (CIntType sz sg)} (p : Control a) :
      Control (.cast a (.integer dst.size dst.signed))
  | tern {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
      (guard : Control g) (yes : Control l) (no : Control r)
      (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg) : Control (.tern g l r)
  | land {sz sg} {l r : CExpr Γ (CIntType sz sg)} (left : Control l) (right : Control r) :
      Control (.binop CLandOp.land l r)
  | lor {sz sg} {l r : CExpr Γ (CIntType sz sg)} (left : Control l) (right : Control r) :
      Control (.binop CLorOp.lor l r)

namespace Control
def ofI32 (a : I32 Γ) : Control a.toExpr := .leaf ⟨a, rfl⟩

private theorem ofCType_size (k : IntKind) : IntKind.ofCType k.size k.signed = k := by
  cases k <;> rfl

/-- Insert C's usual arithmetic conversions *inside* the selected arm.
In particular, two byte operands have a signed-int result. -/
def select {gs gb ls lb rs rb} {g : CExpr Γ (CIntType gs gb)}
    {l : CExpr Γ (CIntType ls lb)} {r : CExpr Γ (CIntType rs rb)}
    (guard : Control g) (yes : Control l) (no : Control r) :
    let dst := commonInt (.ofCType ls lb) (.ofCType rs rb)
    Control (.tern g (.cast l (.integer dst.size dst.signed))
      (.cast r (.integer dst.size dst.signed))) := by
  let dst := commonInt (.ofCType ls lb) (.ofCType rs rb)
  refine .tern guard (.cast dst yes) (.cast dst no) ?_
  rw [ofCType_size]
  cases IntKind.ofCType ls lb <;> cases IntKind.ofCType rs rb <;> rfl

/-- The last index counts the conditional tests, including conversion of a
selected logical operand to zero or one. There is no premise on a skipped
operand's value, initialization, or arithmetic domain. -/
inductive EvalIn (b : IntegerBindings) :
    {sz : CIntSize} → {sg : Bool} → {a : CExpr Γ (CIntType sz sg)} → Control a → Int → Nat → Prop where
  | i32 {a : CExpr Γ CInt32Type} {h x} {src : I32Bindings Γ} (run : I32EvaluatesIn src a x)
      (included : ∀ i y, src.lookup i = some y → b i = some (.s32, y)) :
      EvalIn b (.leaf h : Control a) x 0
  | integer {kind : IntKind} {a : IntegerTerm Γ (.fixed kind)} {x} (run : a.Evaluates b x) :
      EvalIn b (.integer a) x 0
  | cast (dst : IntKind) {sz sg} {a : CExpr Γ (CIntType sz sg)} {p : Control a} {x n}
      (run : EvalIn b p x n) : EvalIn b (.cast dst p) (convertInt dst x) n
  | yes {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
      {wide : promoteInt (.ofCType sz sg) = .ofCType sz sg} {c : Control g} {t : Control l} {f : Control r} {x y n m}
      (test : EvalIn b c x n) (nz : x ≠ 0) (chosen : EvalIn b t y m) :
      EvalIn b (.tern c t f wide) y (n + (m + 1))
  | no {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
      {wide : promoteInt (.ofCType sz sg) = .ofCType sz sg} {c : Control g} {t : Control l} {f : Control r} {y n m}
      (test : EvalIn b c 0 n) (chosen : EvalIn b f y m) :
      EvalIn b (.tern c t f wide) y (n + (m + 1))
  | andSkip {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {n} (left : EvalIn b p 0 n) :
      EvalIn b (.land p q) 0 (n + 1)
  | andRight {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {x y n m}
      (left : EvalIn b p x n) (nz : x ≠ 0) (right : EvalIn b q y m) :
      EvalIn b (.land p q) (if y ≠ 0 then 1 else 0) (n + (m + 2))
  | orSkip {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {x n} (left : EvalIn b p x n) (nz : x ≠ 0) :
      EvalIn b (.lor p q) 1 (n + 1)
  | orRight {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {y n m}
      (left : EvalIn b p 0 n) (right : EvalIn b q y m) :
      EvalIn b (.lor p q) (if y ≠ 0 then 1 else 0) (n + (m + 2))

private def num (x : Int) := lower (.literal x)
private def normalize (use : expr → statement) (v : expr) :=
  statement.Sifthenelse v (use (num 1)) (use (num 0))

/-- Pass the selected result directly to the continuation. Only the final
assignment needs a temporary. Clight evaluates each tested expression once. -/
def emit {sz sg} {a : CExpr Γ (CIntType sz sg)} (p : Control a) (use : expr → statement) : statement :=
  match sz, sg, a, p with
  | _, _, _, .leaf h => use (certifyI32 _ h).val
  | _, _, _, @Control.integer _ _ kind t => use (lowerInteger t.tree)
  | _, _, _, .cast dst p => p.emit (fun v => use (.Ecast v (intType dst)))
  | _, _, _, .tern c t f _ => c.emit (fun v => .Sifthenelse v (t.emit use) (f.emit use))
  | _, _, _, .land l r => l.emit (fun v => .Sifthenelse v (r.emit (normalize use)) (use (num 0)))
  | _, _, _, .lor l r => l.emit (fun v => .Sifthenelse v (use (num 1)) (r.emit (normalize use)))

variable {b : IntegerBindings} {sz : CIntSize} {sg : Bool} {a : CExpr Γ (CIntType sz sg)} {p : Control a}
  {xi : ExternalCalls} {ge : genv} {e : env} {le : temp_env} {mem₀ : mem}
  {fn : function} {k : cont} {last : state}

/-- Concatenate exact silent transitions without assuming anything about
the statements on either side of the cut. -/
theorem join {i j : Nat} {s t u : state} (left : Silent xi ge i s t) (right : Silent xi ge j t u) :
    Silent xi ge (i+j) s u := by
  induction left with
  | done => rw [Nat.zero_add]; exact right
  | next step same _ ih =>
    rw [Nat.add_right_comm]
    exact .next step same (ih right)

/-- A consumer takes a typed value of the chosen branch and proves the
remaining Clight steps. It may perform a load before storing the result. -/
def Accept (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env)
    (le : temp_env) (mem₀ : mem) (last : state) (use : expr → statement) (kind : IntKind) (x : Int) (q : Nat) :=
  ∀ v, typeof v = intType kind → InRange kind x → ExactValue ge e le mem₀ v (intValue kind x) →
    Silent xi ge q (.State fn (use v) k e le mem₀) last

private def Reach (xi : ExternalCalls) (ge : genv) (finish : state → Prop) (n : Nat) (s : state) :=
  ∃ t, Silent xi ge n s t ∧ finish t

private def AcceptAt (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env)
    (le : temp_env) (mem₀ : mem) (finish : state → Prop) (use : expr → statement)
    (kind : IntKind) (x : Int) (q : Nat) :=
  ∀ v, typeof v = intType kind → InRange kind x → ExactValue ge e le mem₀ v (intValue kind x) →
    Reach xi ge finish q (.State fn (use v) k e le mem₀)

variable {finish : state → Prop}

private theorem reach_next {n : Nat} {s t : state}
    (step : ∀ tr u, step1 xi ge s tr u ↔ tr = CompCert4Lean.Common.Events.E0 ∧ u = t)
    (same : memoryOf t = memoryOf s) (tail : Reach xi ge finish n t) :
    Reach xi ge finish (n+1) s := by
  obtain ⟨u, next, done⟩ := tail
  exact ⟨u, .next step same next, done⟩

private theorem normalized {kind : IntKind} {use : expr → statement} {x : Int} {q}
    (post : AcceptAt xi ge fn k e le mem₀ finish use .s32 (if x ≠ 0 then 1 else 0) q) :
    AcceptAt xi ge fn k e le mem₀ finish (normalize use) kind x (q+1) := by
  intro v ty fit res
  refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
  by_cases nz : x ≠ 0
  · rw [ite_eq_left nz] at post ⊢
    exact post _ rfl (by decide) (literal_exact _ _)
  · rw [ite_eq_right nz] at post ⊢
    exact post _ rfl (by decide) (literal_exact _ _)

private theorem signed_range {x} (fit : Fits x) : InRange .s32 x := by
  change -2147483648 ≤ x ∧ x < 2147483648
  unfold Fits at fit
  omega

/-- Pass the chosen expression directly to a verified consumer. -/
private theorem emittedAt {x n} (h : EvalIn b p x n) (matchEnv : IntegerMatches b le)
    {use : expr → statement} {q : Nat} (post : AcceptAt xi ge fn k e le mem₀ finish use (.ofCType sz sg) x q) :
    Reach xi ge finish (n + q) (.State fn (p.emit use) k e le mem₀) := by
  induction h generalizing use q with
  | i32 run included =>
    rw [emit, Nat.zero_add]
    have value := (certifyI32 _ (I32.covers run)).property
    obtain ⟨fit, res⟩ := value.evaluate run (fun i y h => matchEnv i .s32 y (included i y h)) ge e mem₀
    exact post _ value.type_correct (signed_range fit) res
  | integer run =>
    rw [emit, Nat.zero_add]
    rw [ofCType_size] at post
    exact post _ (by rw [lowerInteger_type, IntegerTerm.tree_kind]; rfl) run.range
      (integer_exact run matchEnv ge e mem₀)
  | cast dst _ ih =>
    rw [emit]
    rw [ofCType_size] at post
    apply ih
    intro v ty fit res
    exact post _ rfl (convert_range dst _) (cast_exact _ res (by rw [ty]; exact int_cast _ dst fit _))
  | yes _ nz _ ig it =>
    rw [emit, Nat.add_assoc]
    apply ig
    intro v ty fit res
    rw [Nat.add_right_comm]
    refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
    rw [ite_eq_left nz]
    exact it post
  | no _ _ ig iff =>
    rw [emit, Nat.add_assoc]
    apply ig
    intro v ty fit res
    rw [Nat.add_right_comm]
    refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
    rw [ite_eq_right (by simp)]
    exact iff post
  | andSkip _ il =>
    rw [emit, Nat.add_right_comm, Nat.add_assoc]
    apply il
    intro v ty fit res
    refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
    rw [ite_eq_right (by simp)]
    exact post _ rfl (by decide) (literal_exact _ _)
  | orSkip _ nz il =>
    rw [emit, Nat.add_right_comm, Nat.add_assoc]
    apply il
    intro v ty fit res
    refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
    rw [ite_eq_left nz]
    exact post _ rfl (by decide) (literal_exact _ _)
  | andRight _ nz _ il ir =>
    rw [emit, Nat.add_assoc]
    apply il
    intro v ty fit res
    rw [Nat.add_right_comm, Nat.add_assoc]
    refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
    rw [ite_eq_left nz]
    exact ir (normalized post)
  | orRight _ _ il ir =>
    rw [emit, Nat.add_assoc]
    apply il
    intro v ty fit res
    rw [Nat.add_right_comm, Nat.add_assoc]
    refine reach_next (res.step_if ty fit xi fn _ _ k) rfl ?_
    rw [ite_eq_right (by simp)]
    exact ir (normalized post)

/-- Stop immediately before the selected consumer. Its next step can
change memory, emit events or start a call. The tests themselves are
silent and evaluate the guard on just the chosen path. -/
theorem selected {x n} (h : EvalIn b p x n) (matchEnv : IntegerMatches b le)
    (use : expr → statement) (xi : ExternalCalls) (ge : genv) (fn : function)
    (k : cont) (e : env) (m : mem) :
    ∃ v, typeof v = intType (.ofCType sz sg) ∧
      ExactValue ge e le m v (intValue (.ofCType sz sg) x) ∧
      Silent xi ge n (.State fn (p.emit use) k e le m) (.State fn (use v) k e le m) := by
  let finish : state → Prop := fun s => ∃ v, typeof v = intType (.ofCType sz sg) ∧
    ExactValue ge e le m v (intValue (.ofCType sz sg) x) ∧ s = .State fn (use v) k e le m
  have stop : AcceptAt xi ge fn k e le m finish use (.ofCType sz sg) x 0 :=
    fun v ty _ ev => ⟨_, .done _, v, ty, ev, rfl⟩
  obtain ⟨_, steps, v, ty, ev, rfl⟩ := emittedAt h matchEnv stop
  exact ⟨v, ty, ev, steps⟩

/-- Pass the chosen expression directly to a verified consumer. -/
theorem emitted {x n} (h : EvalIn b p x n) (matchEnv : IntegerMatches b le)
    {use : expr → statement} {q : Nat} (post : Accept xi ge fn k e le mem₀ last use (.ofCType sz sg) x q) :
    Silent xi ge (n + q) (.State fn (p.emit use) k e le mem₀) last := by
  have atLast : AcceptAt xi ge fn k e le mem₀ (· = last) use (.ofCType sz sg) x q :=
    fun v ty fits ev => ⟨last, post v ty fits ev, rfl⟩
  obtain ⟨_, steps, rfl⟩ := emittedAt h matchEnv atLast
  exact steps

theorem EvalIn.range {x n} (h : EvalIn b p x n) : InRange (.ofCType sz sg) x := by
  induction h with
  | i32 run _ => exact signed_range run.inRange
  | integer run => rw [ofCType_size]; exact run.range
  | cast => rw [ofCType_size]; exact convert_range _ _
  | yes _ _ _ _ it => exact it
  | no _ _ _ iff => exact iff
  | andSkip | orSkip => decide
  | andRight | orRight => split <;> decide

/-- The result slot must be distinct from every live input. Uninitialized
locals are free for the enclosing function to reserve for this purpose. -/
def FreshFor (dst : ident) (b : IntegerBindings) : Prop :=
  ∀ i kind x, b i = some (kind, x) → tempId i ≠ dst

/-- The actual destination, result value and cost of one source evaluation. -/
def Result (b : IntegerBindings) (kind : IntKind) (x : Int) (n : Nat)
    (dst : ident) (code : statement) (le : temp_env) : Prop :=
  InRange kind x ∧ IntegerMatches b (PTree.set dst (intValue kind x) le) ∧
  PTree.get dst (PTree.set dst (intValue kind x) le) = some (intValue kind x) ∧
  ∀ xi ge fn k e m, Silent xi ge (n+1) (.State fn code k e le m)
    (.State fn .Sskip k e (PTree.set dst (intValue kind x) le) m)

structure Correct (p : Control a) (dst : ident) (code : statement) : Prop where
  executeIn : ∀ {b x n}, EvalIn b p x n → FreshFor dst b →
    ∀ {le}, IntegerMatches b le → Result b (.ofCType sz sg) x n dst code le

/-- Any admitted source run takes its counted tests and one final assignment.
The certificate fixes the actual statement independently of the input. -/
def certify (p : Control a) (dst : ident) : { code : statement // Correct p dst code } := by
  refine ⟨p.emit (.Sset dst ·), ?_⟩
  constructor
  intro b x n run fresh le matching
  refine ⟨run.range, ?_, PTree.gss _ _ _, ?_⟩
  · intro i kind y found
    exact (PTree.gso (intValue (.ofCType sz sg) x) le (fresh i kind y found)).trans (matching i kind y found)
  · intro xi ge fn k e m
    apply emitted run matching
    intro v _ _ value
    exact .next (value.step_set xi fn dst k) rfl (.done _)

variable {Input : Type v} {bindings : Input → IntegerBindings}
  {value : Input → Int} {tests : Input → Nat}

/-- Export requires definedness on the entire input domain and one destination
fresh for that domain. The generated code is independent of the runtime input. -/
def certifyFor (p : Control a) (dst : ident)
    (run : ∀ i, EvalIn (bindings i) p (value i) (tests i))
    (fresh : ∀ i, FreshFor dst (bindings i)) :
    { code : statement // ∀ i,
      EvalIn (bindings i) p (value i) (tests i) ∧
      observeInt (.ofCType sz sg) (intValue (.ofCType sz sg) (value i)) = some (value i) ∧
      ∀ {le}, IntegerMatches (bindings i) le →
        Result (bindings i) (.ofCType sz sg) (value i) (tests i) dst code le } :=
  ⟨(p.certify dst).val, fun i =>
    ⟨run i, observe_int (run i).range, (p.certify dst).property.executeIn (run i) (fresh i)⟩⟩

theorem EvalIn.checked {kind : IntKind} (t : CheckedInteger Γ bindings (.fixed kind) value)
    (i : Input) : EvalIn (bindings i) (.integer t.term) (value i) 0 :=
  .integer (t.evaluates i)

section Selection
variable {gs ls rs : CIntSize} {gb lb rb : Bool} {g : CExpr Γ (CIntType gs gb)}
    {l : CExpr Γ (CIntType ls lb)} {r : CExpr Γ (CIntType rs rb)}
    {c : Control g} {t : Control l} {f : Control r} {x y : Int} {n m : Nat}

theorem EvalIn.selectYes (test : EvalIn b c x n) (nz : x ≠ 0) (chosen : EvalIn b t y m) :
    EvalIn b (select c t f) (convertInt (commonInt (.ofCType ls lb) (.ofCType rs rb)) y)
      (n + (m + 1)) :=
  .yes test nz (.cast _ chosen)

theorem EvalIn.selectNo (test : EvalIn b c 0 n) (chosen : EvalIn b f y m) :
    EvalIn b (select c t f) (convertInt (commonInt (.ofCType ls lb) (.ofCType rs rb)) y)
      (n + (m + 1)) :=
  .no test (.cast _ chosen)
end Selection

section Logical
variable {ls rs : CIntSize} {lb rb : Bool}
    {l : CExpr Γ (CIntType ls lb)} {r : CExpr Γ (CIntType rs rb)}
    {left : Control l} {right : Control r} {x y : Int} {n m : Nat}

/-- The source binary node requires equal operand types. Converting to U64
preserves truth for all eight integer types, including negative inputs. -/
def logicalAnd (p : Control l) (q : Control r) :=
  land (.cast .u64 p) (.cast .u64 q)

def logicalOr (p : Control l) (q : Control r) :=
  lor (.cast .u64 p) (.cast .u64 q)

private theorem widened_nonzero {kind : IntKind} (h : InRange kind x) :
    convertInt .u64 x ≠ 0 ↔ x ≠ 0 := by
  have bounds : -18446744073709551616 < x ∧ x < 18446744073709551616 := by
    cases kind <;> simp [InRange, lowerBound, span] at h <;> omega
  have eq := convert_mod .u64 x
  change convertInt .u64 x % 18446744073709551616 = x % 18446744073709551616 at eq
  constructor
  · intro nz zero
    subst x
    exact nz rfl
  · intro nz zero
    rw [zero] at eq
    omega

theorem EvalIn.logicalAndSkip (a : EvalIn b left 0 n) :
    EvalIn b (logicalAnd left right) 0 (n+1) :=
  .andSkip (.cast .u64 a)

theorem EvalIn.logicalAndRight (a : EvalIn b left x n) (nz : x ≠ 0) (d : EvalIn b right y m) :
    EvalIn b (logicalAnd left right) (if y ≠ 0 then 1 else 0) (n+(m+2)) := by
  have run := EvalIn.andRight (.cast .u64 a) ((widened_nonzero a.range).mpr nz) (.cast .u64 d)
  simp only [widened_nonzero d.range] at run
  exact run

theorem EvalIn.logicalOrSkip (a : EvalIn b left x n) (nz : x ≠ 0) :
    EvalIn b (logicalOr left right) 1 (n+1) :=
  .orSkip (.cast .u64 a) ((widened_nonzero a.range).mpr nz)

theorem EvalIn.logicalOrRight (a : EvalIn b left 0 n) (d : EvalIn b right y m) :
    EvalIn b (logicalOr left right) (if y ≠ 0 then 1 else 0) (n+(m+2)) := by
  have run := EvalIn.orRight (.cast .u64 a) (.cast .u64 d)
  simp only [widened_nonzero d.range] at run
  exact run
end Logical

/- The original I32 API is a specialization of the same execution theorem. -/
section Signed
variable {src : I32Bindings Γ} {exp : CExpr Γ CInt32Type} {term : Control exp}

def signedBindings (src : I32Bindings Γ) : IntegerBindings :=
  fun i => (src.lookup i).map (.s32, ·)

abbrev Eval (src : I32Bindings Γ) (term : Control exp) (x : Int) (n : Nat) :=
  EvalIn (signedBindings src) term x n

theorem EvalIn.leaf {x h} (run : I32EvaluatesIn src exp x) :
    Eval src (.leaf h : Control exp) x 0 :=
  .i32 run (fun i y found => by simp [signedBindings, found])

theorem Eval.fits {x n} (run : Eval src term x n) : Fits x := by
  have fit := run.range
  change -2147483648 ≤ x ∧ x < 2147483648 at fit
  unfold Fits
  omega

def Fresh (dst : ident) (src : I32Bindings Γ) : Prop :=
  ∀ i x, src.lookup i = some x → tempId i ≠ dst

theorem Correct.execute {dst code} (cert : Correct term dst code) {x n}
    (run : Eval src term x n) (fresh : Fresh dst src) {le} (matching : Matches src.lookup le) :
    Fits x ∧ Matches src.lookup (PTree.set dst (represent x) le) ∧
    PTree.get dst (PTree.set dst (represent x) le) = some (represent x) ∧
    ∀ xi ge fn k e m, Silent xi ge (n+1) (.State fn code k e le m)
      (.State fn .Sskip k e (PTree.set dst (represent x) le) m) := by
  have live : FreshFor dst (signedBindings src) := by
    intro i kind y h
    obtain ⟨z, found, _⟩ := Option.map_eq_some_iff.mp h
    exact fresh i z found
  have init : IntegerMatches (signedBindings src) le := by
    intro i kind y h
    obtain ⟨z, found, eq⟩ := Option.map_eq_some_iff.mp h
    cases eq
    exact matching i _ found
  obtain ⟨_, kept, result, steps⟩ := cert.executeIn run live init
  exact ⟨Eval.fits run, fun i z h => kept i .s32 z (by simp [signedBindings, h]), result, steps⟩
end Signed
end Control
end LeanC.Native
