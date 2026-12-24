import LeanC.Native.ParameterReturn

/-! The target rule exposes exactly the value returned by the first
statement, in the resulting memory and the designated temporary. -/
namespace LeanC.Native.Resource
open LeanC LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem Saved.bind {ge : genv} {fn : function} {k : cont} {e : env} {le : temp_env} {m : mem}
    {xi : ExternalCalls} {size : Nat} {left right : RStore [StepCost,Storage]}
    {p q : statement} {Q : Post} (slot : ident) {P : ReturnPost}
    (first : Executes standard left size xi ge fn (.Kseq q k) e le m p
      (fun tr out after => ∃ v, out = PTree.set slot v le ∧ P tr v after))
    (second : ∀ tr v after, P tr v after →
      PTree.get slot (PTree.set slot v le) = some v →
      Executes standard right size xi ge fn k e (PTree.set slot v le) after q
        (fun more => Q (Eapp tr more))) :
    Executes standard (sequenceCost standard pureCosts left right) size xi ge fn k e le m
      (.Ssequence p q) Q := by
  apply Executes.seq (standard_tick _) first
  rintro tr _ after ⟨v,rfl,h⟩
  exact second tr v after h (PTree.gss _ _ _)

end LeanC.Native.Resource

namespace LeanC.Native.Parameters
open LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Code depends only on the ordered formal declarations. -/
def formalOperands (ds : List (ident × Ctypes.type)) := ds.map (fun d => localPlace d.1 d.2)

def savedCall (symbol saved : ident) (types : List Ctypes.type) (ret : Ctypes.type)
    (args : List expr) (next : statement) :=
  statement.Ssequence (callCode (some saved) symbol types ret args) next

/-- Both the call prototype and the argument reads come from the selected
formal declarations. No value from an input tuple enters the code. -/
def forwardFunction (params args : List (ident × Ctypes.type)) (symbol saved : ident)
    (ret : Ctypes.type) (next : statement) (ty : Ctypes.type) (read : expr) :=
  functionBody params ty
    (.Ssequence (savedCall symbol saved (args.map Prod.snd) ret (formalOperands args) next)
      (.Sreturn (some read)))

variable {ge : genv} {e : env} {m next : mem} {ps : List Binding}

/-- Read parameters in any order, allowing repetitions. The type and
datum of each argument come from the same bound parameter. -/
theorem Bound.forward (bound : Bound ge e ps m next) (le : temp_env) (args : List Binding)
    (present : ∀ a ∈ args, a ∈ ps) :
    ExactArgs ge e le next (formalOperands (formals args)) (args.map Binding.type) (actuals args) := by
  induction args with
  | nil => exact .nil
  | cons a rest ih =>
    exact ExactArgs.cons (bound.read (present a (.head _)) le) (a.self_cast next)
      (ih (fun b h => present b (.tail a h)))

/-- A framed direct call followed by a continuation. The caller may select
or repeat parameters. Both the callee and the continuation release their
own storage, so only the larger peak is live with the caller's frame. -/
theorem forwardCost (t u : StepCost) (a b : CellCost) :
    sequenceCost standard pureCosts
      (invocationCost standard pureCosts (costs t a CResource.zero))
      (costs u b CResource.zero) =
    costs ⟨fun n => t.val n + u.val n + 4⟩ ⟨fun n => max (a.val n) (b.val n)⟩
      CResource.zero := by
  change costs ⟨fun n => 1 + ((1 + (t.val n + 1)) + (1 + u.val n))⟩
    ⟨fun n => max 0 (0 + max (max 0 (0 + max (a.val n) (0 + 0))) (0 + max 0 (0 + b.val n)))⟩
    CResource.zero = _
  rw [show (fun n => 1 + ((1 + (t.val n + 1)) + (1 + u.val n))) =
      (fun n => t.val n + u.val n + 4) by funext n; omega]
  simp only [Nat.zero_add,Nat.zero_max,Nat.max_zero]

/-- Forwarding reads the initialized formal values. The consumer receives
the actual post-call memory and the saved result. The final expression must
be valid there. Release needs only the fresh frame and the requested postcondition. -/
theorem forwardReturnWith {ps args : List Binding} {ge : genv} {initial : mem}
    {xi : ExternalCalls} {size : Nat} {id saved : ident} {fd : fundef}
    {ret ty : Ctypes.type} {next : statement} {read : expr} {out : val}
    {t u : StepCost} {a b : CellCost} {P : mem → ReturnPost} {post : mem → Prop}
    (unique : (ps.map Binding.id).Nodup) (absent : id ∉ (formals ps).map Prod.fst)
    (present : ∀ arg ∈ args, arg ∈ ps)
    (link : Resolves ge empty_env id fd ((formals args).map Prod.snd) ret)
    (callee : ∀ entered, Mem.unchanged_on (fun p _ => Mem.valid_block initial p) initial entered →
      Returns standard (costs t a CResource.zero) size xi ge fd (actuals args) entered (P entered))
    (consume : ∀ {e m entered released}, Frame ge ps initial e m entered released →
      ∀ fn k tr v after, P entered tr v after →
      let le := PTree.set saved v (create_undef_temps [])
      PTree.get saved le = some v →
      Executes standard (costs u b CResource.zero) size xi ge fn k e le after next
        (fun more last changed =>
          Eapp tr more = E0 ∧ Mem.unchanged_on (fun p _ => ¬Mem.valid_block initial p) entered changed ∧
          (∀ final, Mem.unchanged_on (fun p _ => Mem.valid_block initial p) changed final → post final) ∧
          ∃ raw, ExactValue ge e last changed read raw ∧
            Cop.sem_cast raw (typeof read) ty changed = some out)) :
    Returns standard (costs ⟨fun i => t.val i + u.val i + 8⟩
      ⟨fun i => frameBytes ge (formals ps) + max (a.val i) (b.val i)⟩ CResource.zero)
      size xi ge (.Internal (forwardFunction (formals ps) (formals args) id saved ret next ty read))
      (actuals ps) initial (fun tr v final => tr = E0 ∧ v = out ∧
        post final) := by
  obtain ⟨e,m,entered,released,f⟩ := frame_exists ge initial unique
  have visible := (frame_lookup f.alloc absent).trans (PTree.gempty ..)
  have resolved : Resolves ge e id fd ((formals args).map Prod.snd) ret := ⟨link.1,visible,link.2.2⟩
  have actual : ExactArgs ge e (create_undef_temps []) entered (formalOperands (formals args))
      ((formals args).map Prod.snd) (actuals args) := by
    simpa [formals,Function.comp_def] using f.bound.forward (create_undef_temps []) args present
  unfold forwardFunction savedCall
  apply f.returnAfter (t := ⟨fun i => t.val i + u.val i + 4⟩)
    (peak := ⟨fun i => max (a.val i) (b.val i)⟩)
  intro fn k
  rw [← forwardCost]
  apply Saved.bind saved (P := P entered)
    (Executes.call (standard_tick _) resolved actual (callee entered f.entry_preserves)
      (fun _ _ _ done => ⟨_,rfl,done⟩))
  exact consume f fn k

/-- Read-only specialization. Earlier callers retain their original frame theorem. -/
theorem forwardReturn {ps args : List Binding} {ge : genv} {initial : mem}
    {xi : ExternalCalls} {size : Nat} {id saved : ident} {fd : fundef}
    {ret ty : Ctypes.type} {next : statement} {read : expr} {out : val}
    {t u : StepCost} {a b : CellCost} {P : mem → ReturnPost}
    (unique : (ps.map Binding.id).Nodup) (absent : id ∉ (formals ps).map Prod.fst)
    (present : ∀ arg ∈ args, arg ∈ ps)
    (link : Resolves ge empty_env id fd ((formals args).map Prod.snd) ret)
    (callee : ∀ entered, Mem.unchanged_on (fun p _ => Mem.valid_block initial p) initial entered →
      Returns standard (costs t a CResource.zero) size xi ge fd (actuals args) entered (P entered))
    (consume : ∀ {e m entered released}, Frame ge ps initial e m entered released →
      ∀ fn k tr v after, P entered tr v after →
      let le := PTree.set saved v (create_undef_temps [])
      PTree.get saved le = some v →
      Executes standard (costs u b CResource.zero) size xi ge fn k e le after next
        (fun more last changed =>
          Eapp tr more = E0 ∧ Mem.unchanged_on (fun p _ => Mem.valid_block entered p) entered changed ∧
          ∃ raw, ExactValue ge e last changed read raw ∧
            Cop.sem_cast raw (typeof read) ty changed = some out)) :
    Returns standard (costs ⟨fun i => t.val i + u.val i + 8⟩
      ⟨fun i => frameBytes ge (formals ps) + max (a.val i) (b.val i)⟩ CResource.zero)
      size xi ge (.Internal (forwardFunction (formals ps) (formals args) id saved ret next ty read))
      (actuals ps) initial (fun tr v final => tr = E0 ∧ v = out ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block initial p) initial final) := by
  apply forwardReturnWith (ps := ps) (args := args) (P := P) (t := t) (u := u)
    (a := a) (b := b) unique absent present link callee
  intro e m entered released f fn k tr v after done le held
  apply Total.weaken (consume f fn k tr v after done held)
  rintro log last ⟨⟨out,changed,eq,quiet,kept,readOut⟩,bill⟩
  refine ⟨⟨_,_,eq,quiet,Mem.unchanged_on_implies _ _ _ _ kept (fun _ _ _ old => old),
    ?_,readOut⟩,bill⟩
  intro final freed
  apply Mem.unchanged_on_trans _ _ entered _ f.entry_preserves
  exact Mem.unchanged_on_trans _ _ changed _
    (Mem.unchanged_on_implies _ _ _ _ kept fun _ _ _ old => old) freed

end LeanC.Native.Parameters
