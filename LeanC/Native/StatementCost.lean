import LeanC.Native.OperandResources

/-! Composition of standard Clight statement bounds measured at
different input sizes. These are transition counts at a concrete size,
independent of the source complexity proof. -/
namespace LeanC.Native.StatementCost
open LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def cost (t : Nat) := costs ⟨fun _ => t⟩ CResource.zero CResource.zero

variable {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {p q : statement} {post : Post}
    {n r N : Nat} {t u : StepCost}

/-- Reindex only standard costs. Each of the three bounds is checked at
its original and new size on the very same execution. -/
theorem repriceRecorded {a b c d : CellCost} {finish : History → temp_env → mem → Prop}
    (run : ExecutesRecorded standard (costs t a b) n xi ge fn k e le m p finish)
    (time : t.val n ≤ u.val N) (peak : a.val n ≤ c.val N) (retained : b.val n ≤ d.val N) :
    ExecutesRecorded standard (costs u c d) N xi ge fn k e le m p finish := by
  apply Total.weaken run
  rintro _ _ ⟨done,paid⟩
  exact ⟨done,standard_iff.mpr ((standard_iff.mp paid).relax time peak retained)⟩

theorem reprice
    (run : Executes standard (costs t CResource.zero CResource.zero) n xi ge fn k e le m p post)
    (time : t.val n ≤ u.val N) :
    Executes standard (costs u CResource.zero CResource.zero) N xi ge fn k e le m p post :=
  repriceRecorded (finish := fun xs => post (events xs)) run time (Nat.le_refl _) (Nat.le_refl _)

/-- Two sequencing transitions are paid in addition to both statement
costs. The second statement receives the actual environment and memory
reached by the first, even if their input sizes differ. -/
theorem seq (N : Nat) {P : temp_env → mem → Prop}
    (first : Executes standard (costs t CResource.zero CResource.zero) n xi ge fn
      (.Kseq q k) e le m p (fun tr l w => tr = E0 ∧ P l w))
    (second : ∀ l w, P l w →
      Executes standard (costs u CResource.zero CResource.zero) r xi ge fn k e l w q post) :
    Executes standard (cost (t.val n + u.val r + 2)) N xi ge fn k e le m (.Ssequence p q) post := by
  have left : Executes standard (cost (t.val n)) N xi ge fn (.Kseq q k) e le m p
      (fun tr l w => tr = E0 ∧ P l w) :=
    reprice first (Nat.le_refl _)
  rw [show cost (t.val n + u.val r + 2) =
      sequenceCost standard pureCosts (cost (t.val n)) (cost (u.val r)) by
    rw [show t.val n + u.val r + 2 = 1 + (t.val n + (1 + u.val r)) by omega]
    rfl]
  apply Executes.seq (standard_tick N) left
  rintro _ l w ⟨rfl,ok⟩
  exact reprice (second l w ok) (Nat.le_refl _)

/-- A temporary assignment and its sequencing transitions preserve
the peak of the following statement, even if it contains a call. -/
theorem setThenPeak {a : expr} {x : val} {dst : ident} {size : Nat} {body : statement}
    {peak : CellCost} (value : ExactValue ge e le m a x)
    (rest : Executes standard (costs t peak CResource.zero) size xi ge fn k e
      (PTree.set dst x le) m body post) :
    Executes standard (costs ⟨fun i => t.val i + 3⟩ peak CResource.zero) size xi ge fn k e le m
      (.Ssequence (.Sset dst a) body) post := by
  have first : Executes standard pureCosts size xi ge fn (.Kseq body k) e le m (.Sset dst a)
      (fun tr l w => tr = E0 ∧ l = PTree.set dst x le ∧ w = m) :=
    Executes.set value (standard_tick size _ _ rfl) ⟨rfl,rfl,rfl⟩
  have price : sequenceCost standard pureCosts pureCosts (costs t peak CResource.zero) =
      costs ⟨fun i => t.val i + 3⟩ peak CResource.zero := by
    change costs ⟨fun i => 1+(1+(1+t.val i))⟩
      ⟨fun i => max 0 (0 + max 0 (0 + max 0 (0 + peak.val i)))⟩ CResource.zero = _
    rw [show (fun i => 1+(1+(1+t.val i))) = (fun i => t.val i + 3) by funext i; omega]
    simp only [Nat.zero_add,Nat.zero_max]
  rw [← price]
  apply Executes.seq (standard_tick size) first
  rintro _ _ _ ⟨rfl,rfl,rfl⟩
  exact rest

/-- One evaluated temporary assignment plus both sequence transitions. -/
theorem setThen {a : expr} {x : val} {dst : ident} {size : Nat} {body : statement}
    (value : ExactValue ge e le m a x)
    (rest : Executes standard (costs t CResource.zero CResource.zero) size xi ge fn k e
      (PTree.set dst x le) m body post) :
    Executes standard (cost (t.val size + 3)) size xi ge fn k e le m
      (.Ssequence (.Sset dst a) body) post := by
  exact reprice (setThenPeak value rest) (Nat.le_refl _)

end LeanC.Native.StatementCost
