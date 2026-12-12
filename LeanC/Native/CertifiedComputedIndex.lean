import LeanC.Native.CertifiedStatic
import LeanC.Native.ComputedIndex

namespace LeanC.Native.Resource
open LeanC.Native.Static
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Globalenvs

variable {scope : List Type} {γ : Type} [IsCType γ] {sz : CIntSize} {sg : Bool}
    {ix : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {Input : Type u} {bindings : Input → IntegerBindings} {value : Input → Int} {tests : Input → Nat}

/-- The evaluation count and intermediate index occur only in proofs.
The source result is the selected element on each input. -/
def certifyReadIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat)
    (base : CExpr (ScopedDraft scope) γ) (lit : CheckedStaticLiteral)
    (p : Control ix) (id dst : ident)
    (read : ∀ i, ∃ n, Reads lit.source (bindings i) p (value i) n)
    (fresh : ∀ i, Control.FreshFor dst (bindings i))
    (same : resolve base = some lit.source := by rfl)
    (resources : CExpr.ResourceProof ctx (computedExpr base same ix)) :
    Certified ctx extras (computedExpr base same ix)
      (fun src code => ComputedCorrect base lit.source same p src id dst (global lit.source) code ∧
        ∀ i, ∃ n, Reads lit.source (bindings i) p (value i) n)
      (fun i : Input × block => size i.1)
      (fun i xi ge e le m => staticEntry id lit.source i.2 xi ge e le m ∧ IntegerMatches (bindings i.1) le)
      (fun i le m tr le' m' =>
        let z := value i.1
        tr = E0 ∧ m' = m ∧ IntegerMatches (bindings i.1) le' ∧
        le' = PTree.set dst (intValue lit.source.element.kind z) le ∧
        (PTree.get dst le').bind (observeInt lit.source.element.kind) = some z) := by
  have cert := computed_correct lit same p id dst
  refine ⟨resources.transfer rfl, p.emit (consumeIndex id dst lit.source), controlCosts p, ⟨cert, read⟩, ?_⟩
  rintro ⟨i, b⟩ xi ge fn k e le m ⟨⟨ready, visible⟩, matchEnv⟩
  obtain ⟨tests,x,run,lookup⟩ := read i
  obtain ⟨range, preserved, steps⟩ := cert.execute (bindings := bindings i)
    (z := value i) (n := tests) ⟨x,run,lookup⟩ (fresh i) ready visible matchEnv
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (consume_resources run (steps xi fn k) (size i)))
  intro xs last h
  refine ⟨⟨_, _, h.1.result, h.1.silent, rfl, preserved, rfl, ?_⟩, h.2⟩
  erw [PTree.gss, Option.bind_some]
  exact observe_int range

/-- One Clight statement for every input. The index is a checked source
expression, including any control flow. The client supplies a proof
that every selected index lies in the array before any conversion. -/
def certifyComputedIndexIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat)
    (base : CExpr (ScopedDraft scope) γ) (lit : CheckedStaticLiteral)
    (p : Control ix) (id dst : ident)
    (run : ∀ i, Control.EvalIn (bindings i) p (value i) (tests i))
    (inside : ∀ i, 0 ≤ value i ∧ value i < (lit.source.count : Int))
    (fresh : ∀ i, Control.FreshFor dst (bindings i))
    (same : resolve base = some lit.source := by rfl)
    (resources : CExpr.ResourceProof ctx (computedExpr base same ix)) :
    Certified ctx extras (computedExpr base same ix)
      (fun src code => ComputedCorrect base lit.source same p src id dst (global lit.source) code ∧
        ∀ i, Reads lit.source (bindings i) p (Static.result lit.source (value i) (inside i)) (tests i))
      (fun i : Input × block => size i.1)
      (fun i xi ge e le m => staticEntry id lit.source i.2 xi ge e le m ∧ IntegerMatches (bindings i.1) le)
      (fun i le m tr le' m' =>
        let z := Static.result lit.source (value i.1) (inside i.1)
        tr = E0 ∧ m' = m ∧ IntegerMatches (bindings i.1) le' ∧
        le' = PTree.set dst (intValue lit.source.element.kind z) le ∧
        (PTree.get dst le').bind (observeInt lit.source.element.kind) = some z) := by
  have read := fun i => reads_result (run i) (s := lit.source) (inside i)
  let c := certifyReadIn ctx extras size base lit p id dst (bindings := bindings)
    (value := fun i => Static.result lit.source (value i) (inside i))
    (fun i => ⟨_,read i⟩) fresh same resources
  exact ⟨resources,c.code,c.bounds,⟨c.original.1,read⟩,c.execute⟩

/-- A checked integer needs only its signed bounds and a fresh destination.
All index arithmetic is evaluated in the load transition. -/
def certifyIntegerIndexIn {kind : IntKind} (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat)
    (base : CExpr (ScopedDraft scope) γ) (lit : CheckedStaticLiteral)
    (index : CheckedInteger (ScopedDraft scope) bindings (.fixed kind) value) (id dst : ident)
    (inside : ∀ i, 0 ≤ value i ∧ value i < (lit.source.count : Int))
    (fresh : ∀ i, Control.FreshFor dst (bindings i))
    (same : resolve base = some lit.source := by rfl)
    (resources : CExpr.ResourceProof ctx (computedExpr base same index.term.expr)) :=
  certifyComputedIndexIn ctx extras size base lit (.integer index.term) id dst
    (bindings := bindings) (value := value) (tests := fun _ => 0)
    (Control.EvalIn.checked index) inside fresh same resources

/-- The initialization, permissions, evaluation and release all concern
the same global. The step bound includes every test and the final load. -/
theorem computed_index_in_frame (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat)
    (base : CExpr (ScopedDraft scope) γ) (lit : CheckedStaticLiteral)
    (p : Control ix) (id dst : ident)
    (run : ∀ i, Control.EvalIn (bindings i) p (value i) (tests i))
    (inside : ∀ i, 0 ≤ value i ∧ value i < (lit.source.count : Int))
    (free : ∀ i, Control.FreshFor dst (bindings i)) (same : resolve base = some lit.source)
    {prog : Clight.program} {m : mem}
    (installed : Installed prog id lit.source) (init : Genv.init_mem (image prog) = some m)
    (vars : List (ident × Ctypes.type)) (unique : (vars.map Prod.fst).Nodup)
    (fresh : id ∉ vars.map Prod.fst)
    (resources : CExpr.ResourceProof ctx (computedExpr base same ix)) :
    let ge := Clight.globalenv prog
    let c := certifyComputedIndexIn ctx extras size base lit p id dst run inside free same resources
    ∃ e entered b after,
      alloc_variables ge empty_env m vars e entered ∧
      Mem.free_list entered (blocks_of_env ge e) = some after ∧
      Static.Initialized ge id lit.source after b ∧
      ∀ i xi fn k le, IntegerMatches (bindings i) le →
        let start := state.State fn c.code k e le entered
        let z := Static.result lit.source (value i) (inside i)
        Total xi ge start fun xs last =>
          last = .State fn .Sskip k e (PTree.set dst (intValue lit.source.element.kind z) le) entered ∧
          events xs = E0 ∧ Budget start xs last (maxTests p + 1) 0 0 ∧
          extras.Holds ctx.store (size i) start xs last := by
  intro ge c
  obtain ⟨e, entered, b, after, alloc, released, kept, live, visible⟩ :=
    static_frame installed init vars unique fresh
  refine ⟨e, entered, b, after, alloc, released, kept, ?_⟩
  intro i xi fn k le matchEnv start z
  apply (c.guarantees (i,b) xi ge fn k e le entered ⟨⟨live, visible⟩, matchEnv⟩).weaken
  intro xs last h
  obtain ⟨⟨le', m', lastEq, silent, memEq, _, out, _⟩, budget, extra⟩ := h
  exact ⟨by rw [lastEq, memEq, out], silent, budget, extra⟩

end LeanC.Native.Resource
