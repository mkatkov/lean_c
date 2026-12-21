import LeanC.Native.CallIndex
import Examples.SourceObjects

/-! A contract for the existing stateful Clight call rule. -/
namespace TestEffectContracts
open LeanC LeanC.Native LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Clight
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (Eapp E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope ts : List Type} {params : CVarScope ts} {I : Type u}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {size : I → Nat}
    {d : ScalarDecl} {dst : ident} {args : Arguments ctx extras size params}

/-- Exact criterion for deriving a caller predicate from the composed contract.
The predicate can refer to the initial memory. Each callee sees the memory
left by its arguments and only the suffix of the trace. -/
theorem consequence_iff (args : Arguments ctx extras size params) (d : ScalarDecl)
    (dst : ident) (post : Arguments.Ensures I) (i : I) (le : temp_env) (m : mem) (Q : Post) :
    (∀ tr last after, args.Result d dst post i le m tr last after → Q tr last after) ↔
    (∀ first mid changed vs, args.Eval i le m first mid changed vs →
      ∀ rest x after, scalarRange d.kind x →
        post i vs changed rest (scalarDatum d.kind x) after →
        Q (Eapp first rest) (PTree.set dst (scalarDatum d.kind x) mid) after) := by
  constructor
  · intro h first mid changed vs ev rest x after range effect
    exact h _ _ _ ⟨first, mid, changed, vs, rest, x, ev, range, effect, rfl, rfl⟩
  · rintro h _ _ after ⟨first, mid, changed, vs, rest, x, ev, range, effect, rfl, rfl⟩
    exact h first mid changed vs ev rest x after range effect

/-- A per-entry consequence of certifyCallIn. Keep the full argument and
callee observations, all target bounds, and require source admission. As in
certifyCallIn, the supplied fd must separately be justified as the intended
implementation of f before using this as a source implementation theorem. -/
theorem call_contract {symbols : Nat → Option ident} {id : ident} {fd : fundef}
    (f : CFunc) (callee : CVarRef (ScopedDraft scope) (CFunctionType params false d.type))
    (agrees : f.signature = CFunctionType params false d.type)
    (resources : CExpr.ResourceProof ctx (args.source (d := d) f callee agrees))
    (accounted : f.Accounted ctx callee.toNat) (named : MapsSlot symbols callee.toNat id)
    (signature : type_of_fundef fd = .Tfunction args.types (scalarExprType d) cc_default)
    (base : RStore [StepCost, Storage]) (extra : RStore ctx.rs)
    (pre : Arguments.Requires I) (post : Arguments.Ensures I)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (body : ∀ i xi g vs m, pre i xi g vs m →
      Returns (required extras) (withExtras base extra) (size i) xi g fd vs m (post i vs m))
    (result : ∀ i vs m tr v after, post i vs m tr v after →
      ∃ z, scalarRange d.kind z ∧ v = scalarDatum d.kind z)
    (i : I) (xi g fn k e le m)
    (linked : Resolves g e id fd args.types (scalarExprType d))
    (ready : args.Ready i xi g e le m)
    (allowed : ∀ first mid changed vs, args.Eval i le m first mid changed vs →
      pre i xi g vs changed)
    (Q : Post)
    (ensures : ∀ first mid changed vs, args.Eval i le m first mid changed vs →
      pre i xi g vs changed → ∀ rest x after, scalarRange d.kind x →
        post i vs changed rest (scalarDatum d.kind x) after →
        Q (Eapp first rest) (PTree.set dst (scalarDatum d.kind x) mid) after) :
    let call := certifyCallIn (d := d) ctx extras size symbols f id dst callee agrees args
      resources accounted fd named signature base extra pre post tick body result
    let start := state.State fn call.code k e le m
    Total xi g start fun xs last =>
      (∃ final after, last = .State fn .Sskip k e final after ∧
        args.Result d dst post i le m (events xs) final after ∧ Q (events xs) final after) ∧
      Budget start xs last (call.steps.val (size i)) (call.space.peak.val (size i))
        (call.space.retained.val (size i)) ∧
      extras.Holds (args.context extra).store (size i) start xs last := by
  intro call start
  have use := (consequence_iff args d dst post i le m Q).mpr
    (fun t mid changed vs ev => ensures _ _ _ _ ev (allowed t mid changed vs ev))
  apply Total.weaken (call.guarantees i xi g fn k e le m ⟨linked, ready, allowed⟩)
  rintro xs last ⟨⟨final, after, done, out⟩, limits⟩
  exact ⟨⟨final, after, done, out, use _ _ _ out⟩, limits⟩

open LeanC.Native.Static Examples.CopyIndex

/-- The argument is an actual linked call copying cell 0 into cell 2. The
initial table [2, 0, 1] satisfies the proposed precondition. The argument
changes it to [2, 0, 2], so the same precondition fails at dispatch. -/
theorem stale_precondition :
    let arg := ready.operand (ctx := constantContext slots) Fin.val .nil (tempId 0) standard_tick
    let operands := Arguments.cons arg .nil
    let ge := globalenv (Copy.linked slots.length ready.admitted)
    let P := fun m => Initialized ge (poolId slots.length 0) lit.source m (tempId 0) (data 2)
    ∃ m, P m ∧ operands.Ready 2 Main.noProviders ge empty_env (PTree.empty _) m ∧
      ¬ ∀ first mid changed vs, operands.Eval 2 (PTree.empty _) m first mid changed vs →
        P changed := by
  intro arg operands ge P
  obtain ⟨⟨m, _, live⟩, link⟩ := Copy.initialized slots.length ready.admitted
  rw [funext changed.1] at live
  have init : P m := live
  have entry : arg.pre 2 Main.noProviders ge empty_env (PTree.empty _) m := ⟨link, init⟩
  refine ⟨m, init, arg.ready_one entry, ?_⟩
  intro permitted
  obtain ⟨xs, _, _, ⟨mid, after, _, x, out⟩, _⟩ :=
    Total.execution (arg.execute 2 Main.noProviders ge (Main.functionOf [] .Sskip)
      .Kstop empty_env (PTree.empty _) m entry)
  have stale : P after := permitted (Eapp (events xs) E0) mid after [_]
    ⟨_, mid, after, x, E0, [], out, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl⟩
  obtain ⟨⟨_, _, ⟨_, written, _⟩, _⟩, _⟩ := out
  have current := Copy.contents_after copy.action ready.admitted.writable init written
  have impossible := Option.some.inj ((stale.read Examples.CopyIndex.dst).symm.trans (current.read Examples.CopyIndex.dst))
  exact (by decide : intValue .u16 1 ≠ intValue .u16 2) impossible

end TestEffectContracts
