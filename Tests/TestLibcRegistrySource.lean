import Tests.TestLibcFunctionSource
import LeanC.Contract.SizedCall

/-!
Can a pointer prototype use the ordinary invocation and call pricing rules?
The declaration remains a leaf. Check its price against the actual source
activation, even though a leaf's Accounted predicate alone is vacuous.
-/
namespace Tests.LibcRegistry
open LeanC LeanC.BoundedScan LeanC.Tests.LibcLink
open LeanC.LibcMemchr LeanC.LibcLimits
open Examples.CopyIndex (countLaw)

def work := (returnTime (scanWork probeExpr)).val
def cells (n : Nat) := (scanCells probeExpr).val n + Memchr.formals.length
def body (n : Nat) : SourceCosts :=
  SourceCosts.activation (charges probeExpr n) Memchr.formals.length

theorem activation {ctx : ScopedDraft slots} {n : Nat}
    (paid : Admitted (ctx.forActivation Memchr.formals.length) probeExpr n) :
    ctx.requiresCost ⟨work⟩ ⟨cells⟩ ∧ ctx.requiresResources (body n) :=
  ⟨paid.accepted.2,paid.additional.2⟩

theorem body_loads (n : Nat) : (body n loads).val = n := by
  change (charges probeExpr n loads).val + 0 = n
  rw [counted,Nat.add_zero]
  exact Nat.mul_one _

/-- At one fixed ExactCount model, an installed body's one price cannot
both cover the length-one load and meet the length-zero cap. Both lengths
are representable. This does not rule out size-indexed models. -/
theorem fixed_price_insufficient (f : CFunc.{u}) (ok : f.Executable) (size : Nat) :
    ¬ (countLaw.covers (body 1 loads) (f.price ok size loads) ∧
      countLaw.covers (f.price ok size loads) (body 0 loads)) := by
  intro both
  have le : (body 1 loads).val ≤ (body 0 loads).val := countLaw.trans both.1 both.2
  rw [body_loads,body_loads] at le
  omega

variable (client : CProgram.{0})

abbrev callerScope :=
  (programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature ++
    Memchr.formals

abbrev source := Memchr.call work cells client

def site : CallSite :=
  ⟨(programFuncs client).length, (Memchr.declaration work cells).signature, work, cells⟩

/-- Exactly one call at the shifted slot. Its operands are variables. -/
theorem only_call : exprCalls (source client) = [site client] := rfl

/-- Use the existing model, charging one for each byte read and one
for dispatch. Only the single resolved slot has a callee price. -/
def prices (quote : Nat) : SourceCharges ExactCount :=
  { loads with invoke := fun _ s => if s.slot = (site client).slot then ⟨quote⟩ else ⟨0⟩ }

def caller (n t m quote cap : Nat) :=
  ((ScopedDraft.empty (callerScope client)).requiring
    (fun w s => w.val n ≤ t ∧ s.val n ≤ m)).limiting (prices client quote) countLaw ⟨cap⟩

/-- A call-free probe is insensitive to the price of any import. This
lifts the expression rule through the scan and enclosing activation. -/
theorem reprice_activation {scope : List Type} {α : Type} [IsCType α]
    (probe : CExpr (ScopedDraft scope) α) (free : exprCalls probe = [])
    (arity n : Nat) {R : Type} [CResourceType R] [CResource R]
    (model : SourceCharges R) (calls : List Type → CallSite → R) :
    SourceCosts.activation (charges probe n) arity {model with invoke := calls} =
      SourceCosts.activation (charges probe n) arity model :=
  SizedCall.reprice_activation probe free arity n model calls

theorem reprice (n quote : Nat) : (body n (prices client quote)).val = n := by
  unfold body prices
  rw [reprice_activation probeExpr rfl]
  exact body_loads n

theorem expression_iff (n t m quote cap : Nat) :
    CExpr.ResourceProof (caller client n t m quote cap) (source client) ↔
    3 + work n + 1 ≤ t ∧ cells n ≤ m ∧ quote + 1 ≤ cap := by
  let ctx := caller client n t m quote cap
  have bill : ((prices client quote).invoke (callerScope client) (site client)).val = quote := by
    simp [prices]
  have cost : ((source client).operationCharges none (prices client quote)).val = quote + 1 := by
    change 0 + (0 + (0 + (((prices client quote).invoke (callerScope client) (site client)).val + 1))) = _
    simp only [bill,Nat.zero_add]
  have standard : ctx.standardAdmits (source client) ↔ 3 + work n + 1 ≤ t ∧ cells n ≤ m := by
    rw [ScopedDraft.standardAdmits_iff]
    change True ∧ exprTimeBound (source client) n ≤ t ∧ exprMemBound (source client) n ≤ m ↔ _
    rw [source,(Memchr.charges work cells client n).1,(Memchr.charges work cells client n).2,true_and]
  constructor
  · intro paid
    exact ⟨(standard.mp paid.accepted).1,(standard.mp paid.accepted).2,
      cost ▸ (show ((source client).operationCharges none (prices client quote)).val ≤ cap
        from paid.additional.2)⟩
  · rintro ⟨time,mem,limit⟩
    exact .derive (standard.mpr ⟨time,mem⟩) ⟨trivial,Nat.le_trans (Nat.le_of_eq cost) limit⟩

theorem covers_iff (n t m quote cap : Nat) :
    (caller client n t m quote cap).coversCall (callerScope client) (site client) (body n) ↔
    n ≤ quote := by
  change True ∧ (body n (prices client quote)).val ≤
    ((prices client quote).invoke (callerScope client) (site client)).val ↔ _
  rw [reprice,true_and]
  simp [prices]

/-- Check the complete invocation and actual activation under the same
context. A resource proof on the invocation alone accepts an underquote. -/
theorem caller_iff (n t m quote cap : Nat) :
    let ctx := caller client n t m quote cap
    CExpr.ResourceProof ctx (source client) ∧
      ctx.coversCall (callerScope client) (site client) (body n) ↔
    3 + work n + 1 ≤ t ∧ cells n ≤ m ∧ n ≤ quote ∧ quote + 1 ≤ cap := by
  dsimp only
  rw [expression_iff,covers_iff]
  exact ⟨fun ⟨⟨a,b,c⟩,d⟩ => ⟨a,b,d,c⟩,fun ⟨a,b,d,c⟩ => ⟨⟨a,b,c⟩,d⟩⟩

/-- Price the sole import at its actual length. The declaration remains
a leaf, so check the body against coversCall explicitly. -/
theorem caller_paid (n : Nat) :
    let quote := (body n loads).val
    let ctx := caller client n (8 + n * 10) 4 quote (n+1)
    CExpr.ResourceProof ctx (source client) ∧
      ctx.coversCall (callerScope client) (site client) (body n) := by
  apply (caller_iff client ..).mpr
  rw [body_loads]
  have time : work n = 3 + n * 10 + 1 := congrArg (· + 1) (exact_work n)
  have space : cells n ≤ 4 := Nat.add_le_add_right (bounds n).2 3
  exact ⟨by omega,space,Nat.le_refl _,Nat.le_refl _⟩

end Tests.LibcRegistry
