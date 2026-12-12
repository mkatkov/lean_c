import LeanC.Native.Steps

namespace LeanC.Native
open LeanC.Clight
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {Γ : Type u} [CContext Γ]

/-- Structural evidence for the original signed-I32 expression. Both branches
must have a lowering, even when one is undefined on the current input. -/
inductive Control : CExpr Γ CInt32Type → Type 1 where
  | leaf {a} (member : I32.Admitted a) : Control a
  | tern {g l r} (guard : Control g) (yes : Control l) (no : Control r) :
      Control (.tern g l r)
  | land {l r} (left : Control l) (right : Control r) : Control (.binop CLandOp.land l r)
  | lor {l r} (left : Control l) (right : Control r) : Control (.binop CLorOp.lor l r)

namespace Control
def ofI32 (a : I32 Γ) : Control a.toExpr := .leaf ⟨a, rfl⟩

/-- The last index counts the conditional tests, including conversion of a
selected logical operand to zero or one. There is no premise on a skipped
operand's value, initialization, or arithmetic domain. -/
inductive Eval (b : I32Bindings Γ) : {a : CExpr Γ CInt32Type} → Control a → Int → Nat → Prop where
  | leaf {a h x} (run : I32EvaluatesIn b a x) : Eval b (.leaf h : Control a) x 0
  | yes {g l r} {c : Control g} {t : Control l} {f : Control r} {x y n m}
      (test : Eval b c x n) (nz : x ≠ 0) (chosen : Eval b t y m) :
      Eval b (.tern c t f) y (n + (m + 1))
  | no {g l r} {c : Control g} {t : Control l} {f : Control r} {y n m}
      (test : Eval b c 0 n) (chosen : Eval b f y m) :
      Eval b (.tern c t f) y (n + (m + 1))
  | andSkip {l r} {p : Control l} {q : Control r} {n} (left : Eval b p 0 n) :
      Eval b (.land p q) 0 (n + 1)
  | andRight {l r} {p : Control l} {q : Control r} {x y n m}
      (left : Eval b p x n) (nz : x ≠ 0) (right : Eval b q y m) :
      Eval b (.land p q) (if y ≠ 0 then 1 else 0) (n + (m + 2))
  | orSkip {l r} {p : Control l} {q : Control r} {x n} (left : Eval b p x n) (nz : x ≠ 0) :
      Eval b (.lor p q) 1 (n + 1)
  | orRight {l r} {p : Control l} {q : Control r} {y n m}
      (left : Eval b p 0 n) (right : Eval b q y m) :
      Eval b (.lor p q) (if y ≠ 0 then 1 else 0) (n + (m + 2))

private def num (x : Int) := lower (.literal x)
private def normalize (use : expr → statement) (v : expr) :=
  statement.Sifthenelse v (use (num 1)) (use (num 0))

/-- Pass the selected result directly to the continuation. Only the final
assignment needs a temporary. Clight evaluates each tested expression once. -/
def emit {a : CExpr Γ CInt32Type} (p : Control a) (use : expr → statement) : statement :=
  match p with
  | .leaf h => use (certifyI32 _ h).val
  | .tern c t f => c.emit (fun v => .Sifthenelse v (t.emit use) (f.emit use))
  | .land l r => l.emit (fun v => .Sifthenelse v (r.emit (normalize use)) (use (num 0)))
  | .lor l r => l.emit (fun v => .Sifthenelse v (use (num 1)) (r.emit (normalize use)))

variable {b : I32Bindings Γ} {a : CExpr Γ CInt32Type} {p : Control a}
  {xi : ExternalCalls} {ge : genv} {e : env} {le : temp_env} {mem₀ : mem}
  {fn : function} {k : cont} {last : state}

private def Accept (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env)
    (le : temp_env) (mem₀ : mem) (last : state) (use : expr → statement) (x : Int) (q : Nat) :=
  ∀ v, typeof v = scalarType .signedInt → Fits x → Exact ge e le mem₀ v x →
    Silent xi ge q (.State fn (use v) k e le mem₀) last

private theorem normalized {use : expr → statement} {x : Int} {q}
    (post : Accept xi ge fn k e le mem₀ last use (if x ≠ 0 then 1 else 0) q) :
    Accept xi ge fn k e le mem₀ last (normalize use) x (q+1) := by
  intro v ty fit res
  refine .next (res.step_if ty fit xi fn _ _ k) ?_
  by_cases nz : x ≠ 0
  · rw [ite_eq_left nz] at post ⊢
    exact post _ rfl (by decide) (literal_exact _ _)
  · rw [ite_eq_right nz] at post ⊢
    exact post _ rfl (by decide) (literal_exact _ _)

private theorem emitted {x n} (h : Eval b p x n) (matchEnv : Matches b.lookup le)
    {use : expr → statement} {q : Nat} (post : Accept xi ge fn k e le mem₀ last use x q) :
    Silent xi ge (n + q) (.State fn (p.emit use) k e le mem₀) last := by
  induction h generalizing use q with
  | leaf run =>
    rw [emit, Nat.zero_add]
    have value := (certifyI32 _ (I32.covers run)).property
    obtain ⟨fit, res⟩ := value.evaluate run matchEnv ge e mem₀
    exact post _ value.type_correct fit res
  | yes _ nz _ ig it =>
    rw [emit, Nat.add_assoc]
    apply ig
    intro v ty fit res
    rw [Nat.add_right_comm]
    refine .next (res.step_if ty fit xi fn _ _ k) ?_
    rw [ite_eq_left nz]
    exact it post
  | no _ _ ig iff =>
    rw [emit, Nat.add_assoc]
    apply ig
    intro v ty fit res
    rw [Nat.add_right_comm]
    refine .next (res.step_if ty fit xi fn _ _ k) ?_
    rw [ite_eq_right (by simp)]
    exact iff post
  | andSkip _ il =>
    rw [emit, Nat.add_right_comm, Nat.add_assoc]
    apply il
    intro v ty fit res
    refine .next (res.step_if ty fit xi fn _ _ k) ?_
    rw [ite_eq_right (by simp)]
    exact post _ rfl (by decide) (literal_exact _ _)
  | orSkip _ nz il =>
    rw [emit, Nat.add_right_comm, Nat.add_assoc]
    apply il
    intro v ty fit res
    refine .next (res.step_if ty fit xi fn _ _ k) ?_
    rw [ite_eq_left nz]
    exact post _ rfl (by decide) (literal_exact _ _)
  | andRight _ nz _ il ir =>
    rw [emit, Nat.add_assoc]
    apply il
    intro v ty fit res
    rw [Nat.add_right_comm, Nat.add_assoc]
    refine .next (res.step_if ty fit xi fn _ _ k) ?_
    rw [ite_eq_left nz]
    exact ir (normalized post)
  | orRight _ _ il ir =>
    rw [emit, Nat.add_assoc]
    apply il
    intro v ty fit res
    rw [Nat.add_right_comm, Nat.add_assoc]
    refine .next (res.step_if ty fit xi fn _ _ k) ?_
    rw [ite_eq_right (by simp)]
    exact ir (normalized post)

theorem Eval.fits {x n} (h : Eval b p x n) : Fits x := by
  induction h with
  | leaf run => exact run.inRange
  | yes _ _ _ _ it => exact it
  | no _ _ _ iff => exact iff
  | andSkip | orSkip => decide
  | andRight | orRight => split <;> decide

/-- The result slot must be distinct from every live input. Uninitialized
locals are free for the enclosing function to reserve for this purpose. -/
def Fresh (dst : ident) (b : I32Bindings Γ) : Prop :=
  ∀ i x, b.lookup i = some x → tempId i ≠ dst

structure Correct (p : Control a) (dst : ident) (code : statement) : Prop where
  execute : ∀ {b x n}, Eval b p x n → Fresh dst b →
    ∀ {le}, Matches b.lookup le →
      Fits x ∧ Matches b.lookup (PTree.set dst (represent x) le) ∧
      PTree.get dst (PTree.set dst (represent x) le) = some (represent x) ∧
      ∀ xi ge fn k e m, Silent xi ge (n+1) (.State fn code k e le m)
        (.State fn .Sskip k e (PTree.set dst (represent x) le) m)

/-- Any admitted source run takes its counted tests and one final assignment.
The certificate fixes the actual statement independently of the input. -/
def certify (p : Control a) (dst : ident) : { code : statement // Correct p dst code } := by
  refine ⟨p.emit (.Sset dst ·), ?_⟩
  constructor
  intro b x n run fresh le matching
  refine ⟨run.fits, ?_, PTree.gss _ _ _, ?_⟩
  · intro i y found
    exact (PTree.gso (represent x) le (fresh i y found)).trans (matching i y found)
  · intro xi ge fn k e m
    apply emitted run matching
    intro v _ _ value
    exact .next (value.step_set xi fn dst k) (.done _)

end Control
end LeanC.Native
