import LeanC.Contract.Table
import LeanC.StaticConstruction

/-! Can a caller derive its arguments from contracts before choosing
the table writers? Each position sees the state after the preceding
positions. Keep the existing argument list, source charges and lowering. -/
namespace LeanC.Contracts.TableArguments
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.IntegerCall LeanC.Contracts.Table

variable {scope : List Type} {lit : CheckedStaticLiteral} {n : Nat}
    {ps : Fin n → Copy.Producer scope lit} {spec : Fin n → TableContract lit}
    {budget : Fin n → DraftCtx} {ks : List IntKind} {pick : Fin ks.length → Fin n}

/-- A single proof about the advertised clauses suffices for any implementations.
The invariant at position j must imply that producer's entry condition.
Its postcondition and frame must establish the next invariant and the
converted value at j. The same slot can occur at multiple positions. -/
theorem chain (checked : ∀ j, CFunc.VerifiedSteps (budget j) (spec j) (ps j).body)
    (inv : Nat → Contents lit → Prop) (args : ParamValues ks)
    (enter : ∀ j s, inv j.val s → Valid lit s → (spec (pick j)).requires () s)
    (leave : ∀ j s x t, inv j.val s → (spec (pick j)).ensures () s x t →
      (∀ a, ¬ (spec (pick j)).modifies () s a → t a = s a) →
      inv (j.val + 1) t ∧ convertInt (ks.get j) x = (args j).val)
    {s} (start : inv 0 s) (valid : Valid lit s) :
    Copy.actualValues ps ks pick s = args ∧ inv ks.length (Copy.afterCalls ps ks pick s) := by
  induction ks generalizing s inv with
  | nil => exact ⟨funext fun j => Fin.elim0 j,start⟩
  | cons k ks ih =>
    have h := checked (pick 0)
    have ok := enter 0 s start valid
    have step := h.checked.ensures _ ⟨s,ok,rfl⟩
    obtain ⟨next,value⟩ := leave 0 s _ _ start step (h.frame s ok)
    obtain ⟨tail,final⟩ := ih (pick := fun j => pick j.succ) (fun i => inv (i+1))
      (fun j => args j.succ) (fun j => enter j.succ) (fun j => leave j.succ) next
      (preserves (ps (pick 0)).body.action valid)
    refine ⟨funext ?_,final⟩
    intro j
    cases j using Fin.cases with
    | zero => exact Subtype.ext value
    | succ j => exact congrFun tail j

variable {I : Type} {values : I → Contents lit} {expected : I → ParamValues ks}
    {d : ScalarDecl} {out : I → d.Value}
    {ref : CVarRef (ScopedDraft scope) (CFunctionType (parameters ks) false d.type)}

private theorem sum_mono {lo hi : Fin n → Nat} (le : ∀ j, lo j ≤ hi j) :
    Copy.sumFor lo ks pick ≤ Copy.sumFor hi ks pick := by
  induction ks with
  | nil => exact Nat.le_refl _
  | cons _ _ ih => exact Nat.add_le_add (le _) (ih (pick := fun j => pick j.succ))

/-- Uniform admission for replacements under numerical limits. The contract
pays for each body. The call and conversion add one unit apiece. Use the
existing application proof, including the checks on unused producer slots. -/
theorem substitute [Nonempty I]
    (checked : ∀ j, CFunc.VerifiedSteps (budget j) (spec j) (ps j).body)
    (consumer : ScalarBodyFor ks d expected out)
    (matchArgs : ∀ i, Copy.actualValues ps ks pick (values i) = expected i)
    (unique : ∀ j k, (ps j).slot.toNat = (ps k).slot.toNat → j = k)
    (distinct : ∀ j, (ps j).slot.toNat ≠ ref.toNat)
    (writable : lit.source.form ≠ .stringStorage) (valid : ∀ i, Valid lit (values i))
    (work cells : Nat)
    (each : ∀ j, (spec j).time 0 + 1 ≤ work ∧ (spec j).memory 0 ≤ cells)
    (total : Copy.sumFor (fun j => (spec j).time 0 + 2) ks pick +
      (exprTimeFn consumer.term.expr 0 + 1) + 1 ≤ work)
    (frame : ks.length ≤ cells) :
    ∃ body : ScalarBodyFor ks d (fun i => Copy.actualValues ps ks pick (values i)) out,
      body.term.expr = consumer.term.expr ∧
      Copy.Applied values ps pick body ref ((ScopedDraft.empty scope).requiring
        (fun w m => ∀ n, w.val n ≤ work ∧ m.val n ≤ cells)) := by
  have prices (j : Fin n) := (checked j).checked.bounds 0
  have costs (j : Fin n) := Copy.body_costs (ps j).body 0
  have bounds (j : Fin n) : 5 * Copy.writes (ps j).body.action + 4 ≤ (spec j).time 0 ∧
      lit.source.count ≤ (spec j).memory 0 :=
    ⟨(costs j).1 ▸ (prices j).1,(costs j).2 ▸ (prices j).2⟩
  have all : Copy.sumFor (Copy.sourceWork ps) ks pick ≤
      Copy.sumFor (fun j => (spec j).time 0 + 2) ks pick :=
    sum_mono fun j => Nat.add_le_add_right (bounds j).1 2
  have eq : (fun i => Copy.actualValues ps ks pick (values i)) = expected := funext matchArgs
  subst expected
  refine ⟨consumer,rfl,(Copy.applied_iff _ _ _ _ _ _ _).mpr
    ⟨unique,distinct,writable,inferInstance,valid,?_,?_,frame⟩⟩
  · intro j
    exact ⟨Nat.le_trans (Nat.succ_le_succ (bounds j).1) (each j).1,
      Nat.le_trans (bounds j).2 (each j).2⟩
  · exact Nat.le_trans (Nat.succ_le_succ (Nat.add_le_add_right all _)) total

end LeanC.Contracts.TableArguments
