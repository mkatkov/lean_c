import LeanC.Contract.TableArguments
import LeanC.Native.CallIndex

namespace LeanC.Native.TableArguments
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.IntegerCall LeanC.Contracts.Table

variable {scope : List Type} {lit : CheckedStaticLiteral} {n : Nat}
    {ps : Fin n → Copy.Producer scope lit} {spec : Fin n → TableContract lit}
    {budget : Fin n → DraftCtx} {ks : List IntKind} {pick : Fin ks.length → Fin n}

variable {I : Type} {values : I → Contents lit} {expected : I → ParamValues ks}
    {d : ScalarDecl} {out : I → d.Value}
    {ref : CVarRef (ScopedDraft scope) (CFunctionType (parameters ks) false d.type)}

open LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- At dispatch use the library's actual evaluation postcondition. It
preserves the caller's saved prefix and initializes the table required
by the consumer. The result holds for every context admitting this call. -/
theorem dispatch {ctx : ScopedDraft scope}
    {consumer : ScalarBodyFor ks d (fun i => Copy.actualValues ps ks pick (values i)) out}
    (h : Copy.Applied values ps pick consumer ref ctx)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i xi g e le m} (links : h.Links g e)
    (init : Initialized g (poolId (scope.length + ks.length) 0) lit.source m b (values i))
    (args : ParamValues ks) (post : Contents lit → Prop)
    (source : Copy.actualValues ps ks pick (values i) = args ∧
      post (Copy.afterCalls ps ks pick (values i))) :
    let operands := h.operands size extras b tick
    operands.Ready i xi g e le m ∧
    ∀ tr last after vals, operands.Eval i le m tr last after vals →
      tr = E0 ∧ vals = actuals (bindingsFor args 0) ∧
      (∃ s, Initialized g (poolId (scope.length + ks.length) 0) lit.source after b s ∧ post s) ∧
      ∀ j, j ≤ scope.length → PTree.get (tempId j) last = PTree.get (tempId j) le := by
  intro operands
  refine ⟨Copy.argument_entry size extras b tick h.admitted h.permits h.names.1 ks pick
    values _ links.1 init,?_⟩
  intro tr last after vals run
  obtain ⟨silent,written,computed,kept⟩ := Copy.argument_results size extras b tick
    h.admitted h.permits h.names.1 (ks := ks) (pick := pick) (vs := values)
    (start := scope.length+1) run
  refine ⟨silent,?_,⟨_,written.initialized h.writable init,source.2⟩,fun j before => kept j (Nat.lt_succ_of_le before)⟩
  rw [← source.1]
  exact computed 0

end LeanC.Native.TableArguments
