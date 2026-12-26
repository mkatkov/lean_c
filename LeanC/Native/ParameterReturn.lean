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

/-- A parameter argument and the same datum copied into a fresh
local undergo the identical representation-preserving conversion. -/
theorem Binding.self_cast (a : Binding) (m : mem) :
    Cop.sem_cast a.datum a.type a.type m = some a.datum := by
  cases a with
  | mk _ d _ h =>
    have ok := scalar_cast d h m
    rw [scalar_unqualified] at ok
    exact ok
  | address => rfl

/-- Bind the exact representation read from a scalar object. -/
theorem Binding.storage_datum (id : ident) (d : ScalarDecl) (z : Int) (range : scalarRange d.kind z) :
    (Binding.input id d (d.fromStorage z range)).datum = scalarDatum d.kind z := by
  cases d with
  | integer => rfl
  | floating fmt =>
    change floatValue fmt (BitVec.ofInt fmt.width ((BitVec.ofInt fmt.width z).toNat : Int)) = _
    rw [BitVec.ofInt_natCast,BitVec.ofNat_toNat,BitVec.setWidth_eq]
    rfl

/-- Computed arguments use the same parameter binding as a stored
argument of the same type and representation. -/
theorem Binding.argument_datum (id : ident) (d : ScalarDecl) (x : d.Value) :
    (Binding.input id d (d.asInput x)).datum = scalarDatum d.kind (d.stored x) := by
  have rep : d.asInput x = d.fromStorage (d.stored x) (d.stored_range x) := by cases d <;> rfl
  rw [rep, Binding.storage_datum]

variable {g : genv} {e : env} {ps : List Binding} {initial m next after : mem}

theorem alloc_unique {vars e₀ e' m'} (a : alloc_variables g e₀ initial vars e m)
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
def functionBody (params : List (ident × Ctypes.type)) (ty : Ctypes.type) (body : statement) : function :=
  { Main.returning ty [] body with fn_params := params }

def returnExpr (params : List (ident × Ctypes.type)) (ty : Ctypes.type) (body : expr) : function :=
  functionBody params ty (.Sreturn (some body))

/-- The scalar and aggregate writers store into the selected place and
evaluate that same place again after the store. -/
def storeAndReturn (params : List (ident × Ctypes.type)) (ty : Ctypes.type)
    (place rhs : expr) : function :=
  functionBody params ty (.Ssequence (.Sassign place rhs) (.Sreturn (some place)))

def returning (ps : List Binding) (ty : Ctypes.type) (body : expr) : function :=
  returnExpr (formals ps) ty body

theorem Frame.enterBody (h : Frame g ps initial e m next after)
    (ty : Ctypes.type) (body : statement) (xi : ExternalCalls) (k : cont) tr last :
    let f := functionBody (formals ps) ty body
    step1 xi g (.Callstate (.Internal f) (actuals ps) k initial) tr last ↔
      tr = E0 ∧ last = .State f body k e (create_undef_temps []) next := by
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
      simpa [var_names,f,functionBody,Main.returning,names] using h.unique
    · change alloc_variables g empty_env initial (formals ps ++ []) e m
      rw [List.append_nil]
      exact h.alloc

theorem Frame.enter (h : Frame g ps initial e m next after)
    (ty : Ctypes.type) (body : expr) (xi : ExternalCalls) (k : cont) tr last :
    let f := returning ps ty body
    step1 xi g (.Callstate (.Internal f) (actuals ps) k initial) tr last ↔
      tr = E0 ∧ last = .State f (.Sreturn (some body)) k e (create_undef_temps []) next :=
  h.enterBody ty (.Sreturn (some body)) xi k tr last

theorem exitBody {le : temp_env} {ty : Ctypes.type} {body : expr} {v out : val}
    {action : statement} (params : List (ident × Ctypes.type))
    (release : Mem.free_list next (blocks_of_env g e) = some after)
    (read : ExactValue g e le next body v)
    (converted : Cop.sem_cast v (typeof body) ty next = some out)
    (xi : ExternalCalls) (k : cont) tr last :
    step1 xi g (.State (functionBody params ty action) (.Sreturn (some body)) k e le next) tr last ↔
      tr = E0 ∧ last = .Returnstate out (call_cont k) after := by
  constructor
  · intro run
    cases run with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
    | step_return_1 _ _ _ _ _ _ _ _ _ eval cast free =>
      cases (read _).mp eval
      cases Option.some.inj (converted.symm.trans cast)
      cases Option.some.inj (release.symm.trans free)
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_return_1 _ _ _ _ _ _ _ _ _ ((read _).mpr rfl) converted release

theorem Frame.exit {ty : Ctypes.type} {body : expr} {v out : val}
    (h : Frame g ps initial e m next after)
    (read : ExactValue g e (create_undef_temps []) next body v)
    (converted : Cop.sem_cast v (typeof body) ty next = some out)
    (xi : ExternalCalls) (k : cont) tr last :
    step1 xi g (.State (returning ps ty body) (.Sreturn (some body)) k e (create_undef_temps []) next) tr last ↔
      tr = E0 ∧ last = .Returnstate out (call_cont k) after :=
  exitBody (action := .Sreturn (some body)) (formals ps) h.free read converted xi k tr last

def costsFor (bytes : Nat) := costs ⟨fun _ => 2⟩ ⟨fun _ => bytes⟩ CResource.zero

def frameHistory (bytes : Nat) : Evidence := fun _ s xs last =>
  events xs = E0 ∧ xs.length = 2 ∧ Budget s xs last 2 bytes 0 ∧
    Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last)

private theorem advance {xi : ExternalCalls} {s t : state} {P : History → state → Prop}
    (edge : ∀ tr last, step1 xi g s tr last ↔ tr = E0 ∧ last = t)
    (rest : Total xi g t (fun xs last => P ((E0,t) :: xs) last)) : Total xi g s P := by
  refine .step ⟨_,_,(edge _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr last step
  obtain ⟨rfl,rfl⟩ := (edge _ _).mp step
  exact rest

/-- A nested call can advance the block counter. Release the original
parameter frame in the actual post-call memory. Preservation supplies
the permissions and the zero-retention bound rules out leaked storage. -/
theorem Frame.release_after (h : Frame g ps initial e m next after) {changed : mem}
    (kept : Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) next changed)
    (growth : Extra next changed 0) :
    ∃ final, Mem.free_list changed (blocks_of_env g e) = some final ∧
      Extra initial final 0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block initial b) changed final := by
  have unique : ((formals ps).map Prod.fst).Nodup := by rw [names]; exact h.unique
  obtain ⟨final,free⟩ := fresh_frame_releases (initialized := changed) h.alloc unique (by
    intro b off fresh perm
    have p := (h.bound.permission b off _ _).mpr perm
    exact (kept.unchanged_on_perm _ _ _ _ fresh (Mem.perm_valid_block _ _ _ _ _ p)).mp p)
  refine ⟨_,free,Extra.released h.alloc unique (h.bound.no_growth.trans growth) free,?_⟩
  exact frame_release_unchanged h.alloc unique free

section
variable {fn : function} {le : temp_env} {a : expr} {v out : val}

/-- Temporary declarations change only the initial temporary environment.
Project onto the existing parameter frame to determine the physical
allocation and initialized memory. -/
theorem Frame.enterWithTemps (h : Frame g ps initial e m next after)
    (params : fn.fn_params = formals ps) (vars : fn.fn_vars = [])
    (xi : ExternalCalls) (k : cont) tr last :
    step1 xi g (.Callstate (.Internal fn) (actuals ps) k initial) tr last ↔
      tr = E0 ∧ last = .State fn fn.fn_body k e (create_undef_temps fn.fn_temps) next := by
  constructor
  · intro run
    cases run with
    | step_internal_function _ _ _ _ _ _ _ entry =>
      cases entry with
      | intro pre distinct alloc bind temps =>
        rw [params, vars] at distinct alloc
        rw [params] at bind
        subst_vars
        have shadow := (h.enterBody fn.fn_return fn.fn_body xi k _ _).mp
          (.step_internal_function _ _ _ _ _ _ _ (.intro pre distinct alloc bind rfl))
        cases shadow.2
        exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    refine .step_internal_function _ _ _ _ _ _ _ (.intro m ?_ ?_ ?_ rfl)
    · apply norepet
      simpa [params,vars,var_names,names] using h.unique
    · rw [params,vars,List.append_nil]
      exact h.alloc
    · rw [params]
      exact (h.bound.exact _).mpr rfl

/-- Return evaluates its expression in the final temporary environment,
converts the result, releases the parameter slots and discards the
continuations local to this invocation. -/
theorem exitWithTemps (freeSlots : Mem.free_list next (blocks_of_env g e) = some after)
    (read : ExactValue g e le next a v)
    (cast : Cop.sem_cast v (typeof a) fn.fn_return next = some out)
    (xi : ExternalCalls) (k' : cont) tr last :
    step1 xi g (.State fn (.Sreturn (some a)) k' e le next) tr last ↔
      tr = E0 ∧ last = .Returnstate out (call_cont k') after := by
  constructor
  · intro run
    cases run with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
    | step_return_1 _ _ _ _ _ _ _ _ _ evaluated converted free =>
      cases (read _).mp evaluated
      cases Option.some.inj (cast.symm.trans converted)
      cases Option.some.inj (freeSlots.symm.trans free)
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_return_1 _ _ _ _ _ _ _ _ _ ((read _).mpr rfl) cast freeSlots

end

/-- The body may invoke another function. Count entry, sequence, resume
and return around its actual history. The outer frame stays live until
the result is read in the final temporary environment. -/
theorem Frame.returnAfterWithTempsPost (temps : List (ident × Ctypes.type))
    {action : statement} {read : expr} {ty : Ctypes.type}
    {t : StepCost} {peak : CellCost} {size : Nat} {xi : ExternalCalls} {post : val → mem → Prop}
    (h : Frame g ps initial e m next after)
    (run : ∀ fn k, Executes standard (costs t peak CResource.zero) size xi g fn k e
      (create_undef_temps temps) next action (fun tr le changed =>
        tr = E0 ∧ Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) next changed ∧
        ∃ out raw, ExactValue g e le changed read raw ∧
          Cop.sem_cast raw (typeof read) ty changed = some out ∧
          ∀ final, Mem.unchanged_on (fun b _ => Mem.valid_block initial b) changed final →
            post out final)) :
    Returns standard (costs ⟨fun n => t.val n + 4⟩
      ⟨fun n => frameBytes g (formals ps) + peak.val n⟩ CResource.zero) size xi g
      (.Internal { functionBody (formals ps) ty (.Ssequence action (.Sreturn (some read))) with
        fn_temps := temps })
      (actuals ps) initial (fun tr v final => tr = E0 ∧ post v final) := by
  intro k contEq
  let ret := statement.Sreturn (some read)
  let fn := { functionBody (formals ps) ty (.Ssequence action ret) with fn_temps := temps }
  let le := create_undef_temps temps
  apply advance (h.enterWithTemps (fn := fn) rfl rfl xi k)
  apply advance (Main.begin_sequence xi g fn action ret k e le next)
  apply Total.thenDo (run fn (.Kseq ret k))
  rintro xs _ ⟨⟨last,changed,rfl,quiet,kept,out,raw,value,cast,finish⟩,paid⟩
  have bound := standard_iff.mp paid
  obtain ⟨final,free,released,same⟩ := h.release_after kept bound.exit
  have exit := exitWithTemps (fn := fn) free value cast xi k
  simp only [contEq] at exit
  apply advance (Main.resume_sequence xi g fn ret k e last changed)
  apply advance exit
  refine .done ⟨⟨out,final,rfl,?_,finish final same⟩,standard_iff.mpr ?_⟩
  · simp only [events,events_append,quiet]
    rfl
  · refine ⟨?_,?_,released⟩
    · simp only [List.length_cons,List.length_append,List.length_nil]
      have length := bound.time
      omega
    · intro x hx
      have live := h.space.1
      have cover : Extra initial next (frameBytes g (formals ps) + peak.val size) :=
        fun ys distinct all => Nat.le_trans (live ys distinct all) (Nat.le_add_right _ _)
      simp only [List.mem_cons,List.mem_append,List.not_mem_nil,or_false] at hx
      rcases hx with rfl|rfl|early|rfl|rfl
      · exact cover
      · exact cover
      · exact live.trans (bound.space x early)
      · exact fun ys distinct all => Nat.le_trans ((live.trans bound.exit) ys distinct all)
          (Nat.le_add_right _ _)
      · exact fun ys distinct all => Nat.le_trans (released ys distinct all) (Nat.zero_le _)

/-- Specialize the dependent result rule to a fixed return value. -/
theorem Frame.returnAfterWithTemps (temps : List (ident × Ctypes.type))
    {action : statement} {read : expr} {ty : Ctypes.type}
    {t : StepCost} {peak : CellCost} {size : Nat} {xi : ExternalCalls} {out : val} {post : mem → Prop}
    (h : Frame g ps initial e m next after)
    (run : ∀ fn k, Executes standard (costs t peak CResource.zero) size xi g fn k e
      (create_undef_temps temps) next action (fun tr le changed =>
        tr = E0 ∧ Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) next changed ∧
        (∀ final, Mem.unchanged_on (fun b _ => Mem.valid_block initial b) changed final → post final) ∧
        ∃ raw, ExactValue g e le changed read raw ∧
          Cop.sem_cast raw (typeof read) ty changed = some out)) :
    Returns standard (costs ⟨fun n => t.val n + 4⟩
      ⟨fun n => frameBytes g (formals ps) + peak.val n⟩ CResource.zero) size xi g
      (.Internal { functionBody (formals ps) ty (.Ssequence action (.Sreturn (some read))) with
        fn_temps := temps })
      (actuals ps) initial (fun tr v final => tr = E0 ∧ v = out ∧
        post final) := by
  apply h.returnAfterWithTempsPost temps (post := fun v final => v = out ∧ post final)
  intro fn k
  apply Total.weaken (run fn k)
  rintro _ _ ⟨⟨le,changed,done,quiet,kept,finish,raw,value,cast⟩,paid⟩
  exact ⟨⟨le,changed,done,quiet,kept,out,raw,value,cast,
    fun final same => ⟨rfl,finish final same⟩⟩,paid⟩

theorem Frame.returnAfter {action : statement} {read : expr} {ty : Ctypes.type}
    {t : StepCost} {peak : CellCost} {size : Nat} {xi : ExternalCalls} {out : val} {post : mem → Prop}
    (h : Frame g ps initial e m next after)
    (run : ∀ fn k, Executes standard (costs t peak CResource.zero) size xi g fn k e
      (create_undef_temps []) next action (fun tr le changed =>
        tr = E0 ∧ Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) next changed ∧
        (∀ final, Mem.unchanged_on (fun b _ => Mem.valid_block initial b) changed final → post final) ∧
        ∃ raw, ExactValue g e le changed read raw ∧
          Cop.sem_cast raw (typeof read) ty changed = some out)) :
    Returns standard (costs ⟨fun n => t.val n + 4⟩
      ⟨fun n => frameBytes g (formals ps) + peak.val n⟩ CResource.zero) size xi g
      (.Internal (functionBody (formals ps) ty (.Ssequence action (.Sreturn (some read)))))
      (actuals ps) initial (fun tr v final => tr = E0 ∧ v = out ∧
        post final) :=
  h.returnAfterWithTemps [] run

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
    apply advance enter
    apply advance exit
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



/-- Five silent transitions through a single store and a return.
The third transition stores into memory, between entry and release. -/
def storeFrameHistory (bytes : Nat) : Evidence := fun _ s xs last =>
  Budget s xs last 5 bytes 0 ∧ ∃ a b c d chunk loc off value,
    xs = [(E0,a),(E0,b),(E0,c),(E0,d),(E0,last)] ∧
    Mem.unchanged_on (fun p _ => Mem.valid_block (memoryOf s) p) (memoryOf s) (memoryOf b) ∧
    Mem.store chunk (memoryOf b) loc off value = some (memoryOf c) ∧
    Mem.unchanged_on (fun p _ => Mem.valid_block (memoryOf s) p) (memoryOf c) (memoryOf last)

def storeFrameCosts (bytes : Nat) := costs ⟨fun _ => 5⟩ ⟨fun _ => bytes⟩ CResource.zero

/-- The return expression sees the actual store. The same frame allocation,
binding and return rules serve pure and writing callees. -/
theorem Frame.storeReturnsRecorded {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {ty : Ctypes.type} {action : statement} {body : expr} {v out : val} {bytes : Nat}
    {post : History → val → mem → Prop} {chunk b off x changed}
    [Supports (storeFrameHistory bytes) extras ctx.store]
    (h : Frame g ps initial e m next after) (amount : frameBytes g (formals ps) = bytes)
    (store : Mem.store chunk next b off x = some changed)
    (read : ExactValue g e (create_undef_temps []) changed body v)
    (converted : Cop.sem_cast v (typeof body) ty changed = some out)
    (result : ∀ k final, Mem.unchanged_on (fun p _ => Mem.valid_block initial p) changed final →
      let ret := statement.Sreturn (some body)
      let seq := statement.Ssequence action ret
      let f := functionBody (formals ps) ty seq
      let le := create_undef_temps []
      post [(E0,.State f seq k e le next),(E0,.State f action (.Kseq ret k) e le next),
        (E0,.State f .Sskip (.Kseq ret k) e le changed),(E0,.State f ret k e le changed),
        (E0,.Returnstate out k final)] out final) (size : Nat) (xi : ExternalCalls)
    (assign : ∀ f k tr t, step1 xi g (.State f action k e (create_undef_temps []) next) tr t ↔
      tr = E0 ∧ t = .State f .Sskip k e (create_undef_temps []) changed) :
    ReturnsRecorded (required extras) (withExtras (storeFrameCosts bytes) ctx.store) size xi g
      (.Internal (functionBody (formals ps) ty (.Ssequence action (.Sreturn (some body)))))
      (actuals ps) initial post := by
  intro k contEq
  obtain ⟨final,free,updated,freed,preserved⟩ := h.release_store store
  rw [amount] at updated
  let ret := statement.Sreturn (some body)
  let seq := statement.Ssequence action ret
  let f := functionBody (formals ps) ty seq
  let le := create_undef_temps []
  let start := state.Callstate (.Internal f) (actuals ps) k initial
  let entry := state.State f seq k e le next
  let before := state.State f action (.Kseq ret k) e le next
  let written := state.State f .Sskip (.Kseq ret k) e le changed
  let returning := state.State f ret k e le changed
  let stop := state.Returnstate out k final
  let P := fun xs last => (∃ v after, last = state.Returnstate v k after ∧ post xs v after) ∧
    storeFrameHistory bytes size start xs last
  have run : standard.Guarantees (storeFrameCosts bytes) size xi g start P := by
    have exit := exitBody (action := seq) (formals ps) free read converted xi k
    simp only [contEq] at exit
    apply advance (h.enterBody ty seq xi k)
    apply advance (Main.begin_sequence xi g f action ret k e le next)
    apply advance (assign f (.Kseq ret k))
    apply advance (Main.resume_sequence xi g f ret k e le changed)
    apply advance exit
    have peak := h.space.1
    rw [amount] at peak
    have budget : Budget start [(E0,entry),(E0,before),(E0,written),(E0,returning),(E0,stop)]
        stop 5 bytes 0 := by
      refine ⟨Nat.le_refl _,?_,freed⟩
      intro item here
      simp only [List.mem_cons,List.not_mem_nil,or_false] at here
      rcases here with rfl|rfl|rfl|rfl|rfl
      · exact peak
      · exact peak
      · exact updated
      · exact updated
      · exact fun ys nodup all => Nat.le_trans (freed ys nodup all) (Nat.zero_le _)
    exact .done ⟨⟨⟨_,_,rfl,result k final preserved⟩,budget,entry,before,written,returning,_,_,_,_,rfl,h.entry_preserves,
      store,preserved⟩,standard_iff.mpr budget⟩
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) (storeFrameHistory bytes)
    run (fun _ _ h => h.2))
  exact fun _ _ h => ⟨h.1.1,h.2⟩

theorem Frame.storeReturns {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {ty : Ctypes.type} {action : statement} {body : expr} {v out : val} {bytes : Nat}
    {post : ReturnPost} {chunk b off x changed}
    [Supports (storeFrameHistory bytes) extras ctx.store]
    (h : Frame g ps initial e m next after) (amount : frameBytes g (formals ps) = bytes)
    (store : Mem.store chunk next b off x = some changed)
    (read : ExactValue g e (create_undef_temps []) changed body v)
    (converted : Cop.sem_cast v (typeof body) ty changed = some out)
    (result : ∀ final, Mem.unchanged_on (fun p _ => Mem.valid_block initial p) changed final →
      post E0 out final) (size : Nat) (xi : ExternalCalls)
    (assign : ∀ f k tr t, step1 xi g (.State f action k e (create_undef_temps []) next) tr t ↔
      tr = E0 ∧ t = .State f .Sskip k e (create_undef_temps []) changed) :
    Returns (required extras) (withExtras (storeFrameCosts bytes) ctx.store) size xi g
      (.Internal (functionBody (formals ps) ty (.Ssequence action (.Sreturn (some body)))))
      (actuals ps) initial post := by
  exact h.storeReturnsRecorded (ctx := ctx) (extras := extras)
    (post := fun xs => post (events xs)) amount store read converted
    (fun _ => result) size xi assign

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
