import Tests.TestRegisteredContract
import LeanC.Native.CallIndex

/-! Substitution in an effectful expression. Use the actual statement
and single-callee image supplied by the existing subscript lowering. -/
namespace TestExpressionContract
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static LeanC.Native.Resource
open Examples.CopyIndex TestRegisteredContract TestRegisteredContract.Trial
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {p : CProgram.{0}} {slot : Nat}
    {u : Contents lit → Contents lit} {o : Contents lit → Int}
    {b : Returning lit u o} {ok : Admitted b requiresBody}

def size (i : Input) := i.index.val

def statementOf (found : programFindFunc p slot = some (.withSteps b ok))
    (pub : Publishes p slot (constantContext []) promised) : statement :=
  ((client found pub).1.covered size .nil).deliver.val

/-- Every admitted input has a matching Clight memory. Every execution
from such a memory returns the original first cell in the result slot.
Retain actual store evidence as well as the final contents. -/
theorem implements (found : programFindFunc p slot = some (.withSteps b ok))
    (pub : Publishes p slot (constantContext []) promised) (i : Input) :
    let slots := (scopeOf p).length
    let ge := globalenv (Copy.linked slots ok)
    let init := fun m => Initialized ge (poolId slots 0) lit.source m (tempId 0) i.state
    (∃ m, init m) ∧
    ∀ m, init m → ∀ xi fn k le,
      let start := state.State fn (statementOf found pub) k empty_env le m
      Total xi ge start fun xs last =>
        (∃ after out, last = .State fn .Sskip k empty_env out after ∧
          HoldsInt out (tempId slots) .u16 (i.state src) ∧
          Copy.written b.action i.state (tempId 0) m after ∧
          Initialized ge (poolId slots 0) lit.source after (tempId 0) (fun _ => i.state src)) ∧
        events xs = E0 ∧ Budget start xs last 13 0 0 := by
  intro slots ge init
  obtain ⟨ready,post,bounds⟩ := client found pub
  have paid := (bounds 0).1
  rw [(Copy.costs b ok (reference found) 0).2.2.2.2.1] at paid
  have cap : 3 * Copy.writes b.action + 7 ≤ 13 := by omega
  refine ⟨Copy.covers ok slots i.state i.valid,?_⟩
  intro m live xi fn k le start
  have link := (Copy.initialized slots ok).2
  apply Total.weaken (ready.implements size .nil _ standard_tick xi fn k le link
    (PTree.gempty _ _) live)
  rintro xs last ⟨⟨after,done,write,next⟩,value,quiet,budget,_⟩
  rw [(post i).1] at value done
  rw [funext (post i).2.1] at next
  exact ⟨⟨_,_,done,value,write,next⟩,quiet,budget.relax cap (Nat.le_refl _) (Nat.le_refl _)⟩

def first := statementOf (b := twice) (ok := twice_ready.admitted) rfl original
def second := statementOf (b := alternate) (ok := alternate_ok.admitted) rfl replacement

theorem unchanged_caller : first = second := rfl

/-- Reuse even the original caller statement with the third callee.
The actual initializer is [2,0,1]. The callee returns index 1 and
the caller reads 1, despite the identical expression and costs. -/
theorem changed_result :
    let ge := globalenv (Copy.linked slots.length wrongReady)
    ∃ m, Initialized ge (poolId slots.length 0) lit.source m (tempId 0) (data 2) ∧
      ∀ xi fn k le,
        let start := state.State fn first k empty_env le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State fn .Sskip k empty_env out after ∧
            HoldsInt out (tempId slots.length) .u16 1) ∧
          events xs = E0 ∧ Budget start xs last 13 0 0 := by
  intro ge
  obtain ⟨⟨m,_,init⟩,link⟩ := Copy.initialized slots.length wrongReady
  rw [show element lit.source = data 2 from funext changed.1] at init
  refine ⟨m,init,?_⟩
  intro xi fn k le start
  have read := same_syntax.2.2.2.1
  apply Total.weaken (read.implements Fin.val .nil _ standard_tick xi fn k le link
    (PTree.gempty _ _) init)
  rintro xs last ⟨⟨_,done,_⟩,value,quiet,budget,_⟩
  exact ⟨⟨_,_,done,value⟩,quiet,budget⟩

end TestExpressionContract
