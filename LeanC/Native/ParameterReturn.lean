import LeanC.Native.Parameters
import LeanC.Native.ScalarStorage
import LeanC.Native.CallResources

namespace LeanC.Native.Parameters
open LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Clight
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.Memdata (size_chunk)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {g : genv} {e : env} {ps : List Binding} {initial m next after : mem}

private theorem alloc_unique {vars e₀ e' m'} (a : alloc_variables g e₀ initial vars e m)
    (b : alloc_variables g e₀ initial vars e' m') : e' = e ∧ m' = m := by
  induction a with
  | nil => cases b; exact ⟨rfl,rfl⟩
  | cons _ _ _ _ _ _ _ _ _ first _ ih =>
    cases b with
    | cons _ _ _ _ _ _ _ _ _ second rest =>
      cases first.symm.trans second
      exact ih rest

theorem norepet {ids : List ident} (h : ids.Nodup) :
    CompCert4Lean.Lib.Coqlib.list_norepet ids := by
  induction ids with
  | nil => exact .nil _
  | cons id rest ih =>
    obtain ⟨absent,distinct⟩ := List.nodup_cons.mp h
    exact .cons _ absent (ih distinct)

/-- The function depends on the declarations alone. Runtime values enter
only through the frame proof. -/
def returnExpr (params : List (ident × Ctypes.type)) (ty : Ctypes.type) (body : expr) : function :=
  { Main.returning ty [] (.Sreturn (some body)) with fn_params := params }

def returning (ps : List Binding) (ty : Ctypes.type) (body : expr) : function :=
  returnExpr (formals ps) ty body

theorem Frame.enter (h : Frame g ps initial e m next after)
    (ty : Ctypes.type) (body : expr) (xi : ExternalCalls) (k : cont) tr last :
    let f := returning ps ty body
    step1 xi g (.Callstate (.Internal f) (actuals ps) k initial) tr last ↔
      tr = E0 ∧ last = .State f (.Sreturn (some body)) k e (create_undef_temps []) next := by
  intro f
  constructor
  · intro run
    cases run with
    | step_internal_function _ _ _ _ _ _ _ entry =>
      cases entry with
      | intro _ _ alloc bind temps =>
        change alloc_variables g empty_env initial (formals ps ++ []) _ _ at alloc
        rw [List.append_nil] at alloc
        obtain ⟨rfl,rfl⟩ := alloc_unique h.alloc alloc
        cases (h.bound.exact _).mp bind
        cases temps
        exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    refine .step_internal_function _ _ _ _ _ _ _ (.intro m ?_ ?_ ((h.bound.exact _).mpr rfl) rfl)
    · apply norepet
      simpa [var_names,f,returning,returnExpr,Main.returning,names] using h.unique
    · change alloc_variables g empty_env initial (formals ps ++ []) e m
      rw [List.append_nil]
      exact h.alloc

theorem Frame.exit {ty : Ctypes.type} {body : expr} {v out : val}
    (h : Frame g ps initial e m next after)
    (read : ExactValue g e (create_undef_temps []) next body v)
    (converted : Cop.sem_cast v (typeof body) ty next = some out)
    (xi : ExternalCalls) (k : cont) tr last :
    step1 xi g (.State (returning ps ty body) (.Sreturn (some body)) k e (create_undef_temps []) next) tr last ↔
      tr = E0 ∧ last = .Returnstate out (call_cont k) after := by
  constructor
  · intro run
    cases run with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
    | step_return_1 _ _ _ _ _ _ _ _ _ eval cast free =>
      cases (read _).mp eval
      cases Option.some.inj (converted.symm.trans cast)
      cases Option.some.inj (h.free.symm.trans free)
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_return_1 _ _ _ _ _ _ _ _ _ ((read _).mpr rfl) converted h.free

def costsFor (bytes : Nat) := costs ⟨fun _ => 2⟩ ⟨fun _ => bytes⟩ CResource.zero

def frameHistory (bytes : Nat) : Evidence := fun _ s xs last =>
  events xs = E0 ∧ xs.length = 2 ∧ Budget s xs last 2 bytes 0 ∧
    Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last)

/-- The actual Clight frame is allocated and initialized on entry,
then freed by return. A context resource sees both transitions and
the memory before, during and after the call. -/
theorem Frame.returns {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {ty : Ctypes.type} {body : expr} {v out : val} {bytes : Nat} {post : ReturnPost}
    [Supports (frameHistory bytes) extras ctx.store]
    (h : Frame g ps initial e m next after) (amount : frameBytes g (formals ps) = bytes)
    (read : ExactValue g e (create_undef_temps []) next body v)
    (converted : Cop.sem_cast v (typeof body) ty next = some out)
    (result : post E0 out after) (size : Nat) (xi : ExternalCalls) :
    Returns (required extras) (withExtras (costsFor bytes) ctx.store) size xi g
      (.Internal (returning ps ty body)) (actuals ps) initial post := by
  intro k contEq
  let f := returning ps ty body
  let start := state.Callstate (.Internal f) (actuals ps) k initial
  let mid := state.State f (.Sreturn (some body)) k e (create_undef_temps []) next
  let stop := state.Returnstate out k after
  let P := fun xs last => (∃ v after, last = state.Returnstate v k after ∧ post (events xs) v after) ∧
    frameHistory bytes size start xs last
  have run : standard.Guarantees (costsFor bytes) size xi g start P := by
    have enter := h.enter ty body xi k
    have exit := h.exit read converted xi k
    simp only [contEq] at exit
    refine .step ⟨_,_,(enter _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr middle step
    obtain ⟨rfl,rfl⟩ := (enter _ _).mp step
    refine .step ⟨_,_,(exit _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr last edge
    obtain ⟨rfl,rfl⟩ := (exit _ _).mp edge
    have budget : Budget start [(E0,mid),(E0,stop)] stop 2 bytes 0 := by
      obtain ⟨peak,freed⟩ := h.space
      rw [amount] at peak
      refine ⟨Nat.le_refl _,?_,freed⟩
      intro x here
      simp only [List.mem_cons,List.not_mem_nil,or_false] at here
      rcases here with rfl|rfl
      · exact peak
      · exact fun ys unique all => Nat.le_trans (freed ys unique all) (Nat.zero_le _)
    exact .done ⟨⟨⟨_,_,rfl,result⟩,rfl,rfl,budget,h.preserves⟩,standard_iff.mpr budget⟩
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) (frameHistory bytes)
    run (fun _ _ h => h.2))
  exact fun _ _ h => ⟨h.1.1,h.2⟩


theorem scalar_signature {K : Type} (decl : K → ScalarDecl) (ks : List K)
    (d : ScalarDecl) (code : expr) :
    type_of_fundef (.Internal (returnExpr (frameLocals decl ks 0) (scalarExprType d) code)) =
      .Tfunction (ks.map fun k => scalarExprType (decl k)) (scalarExprType d) cc_default := by
  change Ctypes.type.Tfunction ((frameLocals decl ks 0).map Prod.snd) _ _ = _
  rw [frame_types]
  rfl

theorem return_cast {d : ScalarDecl} {x : d.Value} {v : val} {code : expr}
    (ty : typeof code = scalarExprType d) (rep : ScalarResult d (d.observe x) v) (m : mem) :
    Cop.sem_cast v (typeof code) (scalarExprType d) m = some v := by
  rw [ty,scalar_stored (x := x) rep]
  have h := scalar_cast d (d.stored_range x) m
  rw [scalar_unqualified] at h
  exact h

/-- The frame reads are proved once from the formal arguments. Run the
actual Clight entry and return in the memory left by the caller. -/
theorem scalar_frame {K : Type} (decl : K → ScalarDecl) {ks : List K}
    (vals : (j : Fin ks.length) → (decl (ks.get j)).Input)
    {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    [Supports (frameHistory (frameSize decl ks)) extras ctx.store]
    {d : ScalarDecl} {code : expr} {x : d.Value}
    (typed : typeof code = scalarExprType d)
    (run : ScalarRunIn (fun g e _ m => ∃ before, Bound g e (frameBindings decl vals 0) before m)
      code d (d.observe x))
    (size : Nat) (xi : ExternalCalls) (g : genv) (m : mem) :
    ∃ v after, ScalarResult d (d.observe x) v ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after ∧
      ∀ post : ReturnPost, post E0 v after →
      Returns (required extras) (withExtras (costsFor (frameSize decl ks)) ctx.store) size xi g
        (.Internal (returnExpr (frameLocals decl ks 0) (scalarExprType d) code)) (actuals (frameBindings decl vals 0)) m post := by
  have distinct : ((frameBindings decl vals 0).map Binding.id).Nodup := by
    rw [← names,frame_formals]
    exact (frame_names _ _ _).1
  obtain ⟨e,allocated,next,after,frame⟩ := frame_exists g m distinct
  obtain ⟨v,rep,read⟩ := run.observed
  have amount : frameBytes g (formals (frameBindings decl vals 0)) = frameSize decl ks := by
    rw [frame_formals,frame_size]
  refine ⟨v,after,rep,frame.preserves,fun post finish => ?_⟩
  have ret := frame.returns (ctx := ctx) (extras := extras) (ty := scalarExprType d)
    (out := v) (post := post) amount (read ⟨_,frame.bound⟩) (return_cast typed rep _) finish size xi
  unfold returning at ret
  rw [frame_formals] at ret
  exact ret

end LeanC.Native.Parameters
