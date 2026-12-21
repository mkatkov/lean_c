import LeanC.Native.Contract.TableArguments
import LeanC.Native.Contract.Nested

/-! Recover the exact ordered destinations for each table producer
from the shared argument execution proof. The producers are straight-line
writers, so each first return is the return of that argument. -/
namespace LeanC.Native.ArgumentHistory
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.Resource LeanC.Native.WriteHistory LeanC.Contracts.Table
open LeanC.Native.IntegerCall LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Discard steps up through the first return, its resumption in the
caller, and the transition into the following statement. This observer
uses no source term, expected log, producer count or cost bound. -/
def following : History → History
  | [] => []
  | (_, .Returnstate ..) :: tail => tail.drop 2
  | _ :: tail => following tail

private theorem following_frame {frame : cont} {inside tail : History}
    (within : ∀ x ∈ inside, Within frame x.2) :
    following (inside ++ tail) = following tail := by
  induction inside with
  | nil => rfl
  | cons x xs ih =>
    have h := within x (.head _)
    have eq := ih (fun y hy => within y (.tail _ hy))
    obtain ⟨_,st⟩ := x
    cases st with
    | Returnstate => exact False.elim h
    | State | Callstate => exact eq

/-- Each use has a concrete call path to the saved sequence continuation.
Observe its writes on the entire remaining history including the consumer.
The next observation starts immediately on resuming that sequence. -/
def Traced (xi : ExternalCalls) (g : genv) (lit : CheckedStaticLiteral) (b : block) :
    History → state → List (List (Cell lit)) → Prop
  | _, _, [] => True
  | xs, last, js :: more =>
    (∀ other, Nested xi g lit b xs last other ↔ other = js) ∧
    ∃ f p q k e le m mid next ys,
      let call := state.State f p (.Kseq q k) e le m
      xs = (E0,call) :: (ys ++ (E0,.State f q k e mid next) :: following xs) ∧
      Actual xi g call ys (.State f .Sskip (.Kseq q k) e mid next) ∧
      Traced xi g lit b (following xs) last more

variable {lit : CheckedStaticLiteral} {g : genv} {b : block} {xi : ExternalCalls}
    {f : function} {k : cont} {e : env} {le : temp_env} {m : mem}
    {u : Contents lit → Contents lit} {o : Contents lit → Int} {body : Returning lit u o}
    {need : SourceRequirement} {s : Contents lit} {table id : ident}
    {dst : Option ident} {logs : List (List (Cell lit))} {n : Nat}

/-- The history alone selects the next operand. -/
theorem Traced.tail {xs : History} {last : state} {js : List (Cell lit)}
    (h : Traced xi g lit b xs last (js :: logs)) :
    Traced xi g lit b (following xs) last logs := by
  obtain ⟨_,_,_,_,_,_,_,_,_,_,_,_,_,rest⟩ := h
  exact rest

/-- The argument count rules out stopping after a shorter prefix. -/
theorem Traced.unique {xs : History} {last : state} {other : List (List (Cell lit))}
    (a : Traced xi g lit b xs last logs) (b' : Traced xi g lit b xs last other)
    (arity : logs.length = other.length) : logs = other := by
  induction logs generalizing xs other with
  | nil => exact (List.length_eq_zero_iff.mp arity.symm).symm
  | cons js logs ih =>
    cases other with
    | nil => cases arity
    | cons us more =>
      have eq := (b'.1 js).mp ((a.1 js).mpr rfl)
      exact congr (congrArg List.cons eq) (ih a.tail b'.tail (Nat.succ.inj arity))

/-- Suffix at a position counted from the start of argument evaluation. -/
def suffix : Nat → History → History
  | 0, xs => xs
  | j + 1, xs => suffix j (following xs)

theorem Traced.position {xs : History} {last : state}
    (h : Traced xi g lit b xs last logs) (j : Fin logs.length) (js : List (Cell lit)) :
    Nested xi g lit b (suffix j.val xs) last js ↔ js = logs.get j := by
  induction logs generalizing xs with
  | nil => exact Fin.elim0 j
  | cons first rest ih =>
    cases j using Fin.cases with
    | zero => exact h.1 js
    | succ j => exact ih h.tail j

/-- Reaching a return from a tree of assignments requires the transitions
already counted by Copy.steps, plus a path from the resulting skip.
No value or store computation is repeated here. -/
private theorem prefix_length (action : SequentialProcess (Write lit) u)
    (emit : ∀ {v}, Write lit v → statement)
    (shape : ∀ a d, ∃ x y, emit (.copy a d) = .Sassign x y)
    {xs : History} {v : val} {frame : cont} {after : mem}
    (path : Actual xi g (.State f (action.fold emit .Ssequence) k e le m) xs
      (.Returnstate v frame after)) :
    ∃ mid ys, Actual xi g (.State f .Sskip k e le mid) ys (.Returnstate v frame after) ∧
      xs.length = Copy.steps action + ys.length := by
  induction action generalizing xs k m with
  | one op =>
    cases op with
    | copy src dst =>
      obtain ⟨lhs,rhs,eq⟩ := shape src dst
      rw [SequentialProcess.fold,eq] at path
      obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
      · cases (show state.State .. = state.Returnstate .. from path)
      obtain ⟨edge,tail⟩ := path
      cases edge with
      | step_assign => exact ⟨_,ys,tail,Nat.add_comm _ 1⟩
      | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  | seq a d left right =>
    rw [SequentialProcess.fold] at path
    obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
    · cases (show state.State .. = state.Returnstate .. from path)
    obtain ⟨edge,tail⟩ := path
    obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp edge
    obtain ⟨mid,zs,rest,len⟩ := left tail
    obtain _ | ⟨⟨tr,t⟩,ws⟩ := zs
    · cases (show state.State .. = state.Returnstate .. from rest)
    obtain ⟨step,next⟩ := rest
    obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp step
    obtain ⟨last,us,run,size⟩ := right next
    refine ⟨last,us,run,?_⟩
    change ys.length + 1 = 1 + (Copy.steps a + (1 + Copy.steps d)) + us.length
    rw [List.length_cons] at len
    omega

private theorem body_length (ready : Admitted body need)
    {xs : History} {v : val} {frame : cont} {after : mem}
    (path : Actual xi g (.Callstate (.Internal (Copy.fn ready table)) [] frame m)
      xs (.Returnstate v frame after)) :
    3 * Copy.writes body.action + 2 ≤ xs.length := by
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
  · cases (show state.Callstate .. = state.Returnstate .. from path)
  obtain ⟨edge,tail⟩ := path
  unfold Copy.fn at edge
  obtain ⟨rfl,rfl⟩ := (Main.enter _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · cases (show state.State .. = state.Returnstate .. from tail)
  obtain ⟨step,more⟩ := tail
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp step
  obtain ⟨mid,us,rest,len⟩ := prefix_length body.action _ (fun _ _ => ⟨_,_,rfl⟩) more
  obtain _ | ⟨⟨tr,t⟩,ws⟩ := us
  · cases (show state.State .. = state.Returnstate .. from rest)
  obtain ⟨resume,finish⟩ := rest
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp resume
  obtain _ | ⟨x,xs⟩ := ws
  · cases (show state.State .. = state.Returnstate .. from finish)
  simp only [List.length_cons] at len ⊢
  have eq := Copy.steps_eq body.action
  omega

private theorem depth (k : cont) : sizeOf (call_cont k) ≤ sizeOf k := by
  induction k <;> simp [call_cont] <;> omega

/-- A later resumption would exceed the original invocation budget.
The first return must therefore lead directly to this split. -/
private theorem first_split (ready : Admitted body need)
    (link : Resolves g e id (.Internal (Copy.fn ready table)) [] (intType .s32))
    (init : Initialized g table lit.source m b s)
    {ys : History} {mid : temp_env} {next : mem}
    (path : Actual xi g (.State f (callCode dst id [] (intType .s32) []) k e le m)
      ys (.State f .Sskip k e mid next))
    (bound : ys.length ≤ 3 * Copy.writes body.action + 4)
    (resume : CompCert4Lean.Common.Events.trace × state) (zs : History) :
    following (ys ++ resume :: zs) = zs := by
  obtain _ | ⟨⟨tr,t⟩,tail⟩ := ys
  · cases (show state.State .. = state.State .. from path)
  obtain ⟨edge,more⟩ := path
  obtain ⟨rfl,rfl⟩ := (resolved_entry link ExactArgs.nil xi f k dst _ _).mp edge
  have away : ¬ Within (.Kcall dst f e le k) (.State f .Sskip k e mid next) := by
    intro same
    have sz := depth k
    rw [show call_cont k = .Kcall dst f e le k from same] at sz
    simp at sz
    omega
  obtain ⟨inside,v,after,rest,rfl,within,run,exit,_⟩ :=
    (segment_iff ready init rfl away more _).mpr rfl
  have len := body_length ready run
  obtain _ | ⟨x,xs⟩ := rest
  · cases (show state.Returnstate .. = state.State .. from exit)
  simp only [List.length_cons,List.length_nil,List.length_append] at len bound
  have short : xs.length = 0 := by omega
  obtain rfl := List.length_eq_zero_iff.mp short
  rw [List.cons_append,following,List.append_assoc,following_frame within]
  · rfl
  · simp

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {ps : Fin n → Copy.Producer scope lit}
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (admitted : ∀ j, Admitted (ps j).body ctx.requiresCost)
    (permit : ∀ j, CExpr.ResourceProof ctx (Copy.call (ps j).body (admitted j) (ps j).slot) ∧
      (CFunc.withSteps.{0} (ps j).body (admitted j)).Accounted ctx (ps j).slot.toNat)
    {ids : Fin n → ident} {symbols : Nat → Option ident}
    (mapped : ∀ j, MapsSlot symbols (ps j).slot.toNat (ids j))

/-- Read the shared argument history proof. The argument list, invocation
bounds and converted results all come from the original operands. -/
theorem traced_of_segments {ks : List IntKind} {pick : Fin ks.length → Fin n}
    {vs : I → Contents lit} {start : Nat} {i : I} {code : statement}
    {xs : History} {out : temp_env} {after : mem}
    (path : Actual xi g (.State f
      ((Copy.arguments size extras b tick admitted permit table mapped ks pick vs start).wrap code)
      k e le m) xs (.State f .Sskip k e out after))
    (parts : (Copy.arguments size extras b tick admitted permit table mapped ks pick vs start).Segments
      i xi g f k e le m code xs (.State f .Sskip k e out after)) :
    Traced xi g lit b xs (.State f .Sskip k e out after)
      (List.ofFn fun j => destinations (ps (pick j)).body.action) := by
  induction ks generalizing vs start le m xs with
  | nil => trivial
  | cons a ks ih =>
    obtain ⟨init,mid,next,ys,zs,_,rfl,actual,_,cost,rest,more⟩ := parts
    have measured : ys.length ≤ ((invocationCost standard oneStepCosts
        (Copy.bodyCost (ps (pick 0)).body standard oneStepCosts)).get .head).val (size i) := cost.1
    rw [invocation_time,Copy.body_standard] at measured
    have split := first_split (admitted (pick 0)) init.1 init.2 actual measured
      (E0,.State f ((Copy.arguments size extras b tick admitted permit table mapped ks
        (fun j => pick j.succ) (fun i => (ps (pick 0)).update (vs i)) (start+1)).wrap code)
        k e mid next) zs
    have tail := ih (pick := fun j => pick j.succ) (vs := fun i => (ps (pick 0)).update (vs i))
      (start := start+1) rest more
    simp only [List.length_cons,List.ofFn_succ]
    refine ⟨fun js => nested_iff (admitted (pick 0)) init.1 init.2 path js,
      f,_,_,k,e,le,m,mid,next,ys,?_,actual,?_⟩
    · exact congrArg (fun tail => _ :: (ys ++ _ :: tail)) split.symm
    · exact split.symm ▸ tail

variable {ks : List IntKind} {vs : I → Contents lit} {d : ScalarDecl} {out : I → d.Value}
    {pick : Fin ks.length → Fin n}
    {consumer : ScalarBodyFor ks d (fun i => Copy.actualValues ps ks pick (vs i)) out}
    {ref : CVarRef (ScopedDraft scope) (CFunctionType (parameters ks) false d.type)}

/-- Each argument occurrence contributes its own ordered list of physical
destinations on the execution yielding the consumer result. Repeated
positions may refer to the same producer. Keep every context obligation. -/
theorem implements (h : Copy.Applied vs ps pick consumer ref ctx)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i : I} (xi : ExternalCalls) (f : function) (k : cont) (le : temp_env)
    (links : h.Links g e)
    (init : Initialized g (poolId (scope.length + ks.length) 0) lit.source m b (vs i)) :
    let start := state.State f (h.assign size extras b tick).code k e le m
    Total xi g start fun xs last =>
      Actual xi g start xs last ∧
      Traced xi g lit b xs last (List.ofFn fun j => destinations (ps (pick j)).body.action) ∧
      (∃ final mid after, last = .State f .Sskip k e final after ∧
        PTree.get (tempId scope.length) final = some (Aggregate.scalarDatum d.kind (d.stored (out i))) ∧
        (∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
        Copy.writesFor ps b ks pick (vs i) m mid ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block mid p) mid after ∧
        Initialized g (poolId (scope.length + ks.length) 0) lit.source after b (Copy.afterCalls ps ks pick (vs i))) ∧
      events xs = E0 ∧ Budget start xs last (Copy.sumFor (Copy.argumentSteps ps) ks pick + 4)
        (parameterBytes ks) 0 ∧
      extras.Holds ((h.operands size extras b tick).context ctx.store).store (size i) start xs last := by
  intro start
  let args := h.operands size extras b tick
  let code := callCode (some (tempId scope.length))
    (Copy.Applied.functionId (scope.length + ks.length) ref.toNat) args.types (scalarExprType d) args.registers
  let base := invocationCost standard oneStepCosts (costsFor (parameterBytes ks))
  let extra := invocationCost extras ctx.store ctx.store
  let post : Post := fun tr final after =>
    tr = E0 ∧
    PTree.get (tempId scope.length) final = some (Aggregate.scalarDatum d.kind (d.stored (out i))) ∧
    (∀ j, j < scope.length → PTree.get (tempId j) final = PTree.get (tempId j) le) ∧
    ∃ mid, Copy.writesFor ps b ks pick (vs i) m mid ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block mid p) mid after
  have entry := h.entry size extras b tick (xi := xi) (le := le) links init
  have run : (required extras).Guarantees (withExtras (args.bounds base) (args.extra extra))
      (size i) xi g start fun xs last =>
        (∃ final after, last = .State f .Sskip k e final after ∧ post (events xs) final after) ∧
        args.Segments i xi g f k e le m code xs last := by
    apply Arguments.executeRecorded (as := args) (Q := post) (code := code)
      (base := base) (more := extra) (tick _) entry.2.1
    intro tr mid changed vals ev
    obtain ⟨rfl,written,computed,kept⟩ := Copy.argument_results size extras b tick h.admitted h.permits
      h.names.1 (table := poolId (scope.length + ks.length) 0)
      (ks := ks) (pick := pick) (vs := vs) (start := scope.length+1) ev
    have exactArgs := ev.exact g e
    rw [computed 0] at exactArgs
    obtain ⟨v,after,observed,same,returns⟩ :=
      (PreparedReturn.integer consumer h.ready).returnsIn (ctx := ctx) extras i xi g changed (size i)
    unfold base extra
    rw [invocation_split]
    apply Executes.call (tick _) entry.1 exactArgs returns
    rintro _ _ _ ⟨rfl,rfl,rfl⟩
    refine ⟨rfl,(PTree.gss _ _ _).trans (congrArg some (scalar_stored (x := out i) observed)),
      ?_,changed,written,same⟩
    intro j lt
    exact (PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))).trans
      (kept j (Nat.lt_succ_of_lt lt))
  apply Total.weaken (Total.record run)
  rintro xs last ⟨path,⟨⟨final,after,eq,quiet,result,kept,mid,written,same⟩,parts⟩,cost⟩
  subst last
  have logs := traced_of_segments size extras b tick h.admitted h.permits h.names.1
    (table := poolId (scope.length + ks.length) 0) (ks := ks) (pick := pick) (vs := vs)
    (start := scope.length+1) (i := i) (code := code) path parts
  have current := written.initialized h.writable init
  have live := current.preserve (Mem.unchanged_on_implies _ _ _ _ same
    (by rintro _ _ rfl _; exact current.valid))
  have bounds : args.bounds base = _ := h.bounds size extras b tick
  rw [bounds] at cost
  obtain ⟨time,space,others⟩ := cost
  exact ⟨path,logs,⟨final,mid,after,rfl,result,kept,written,same,live⟩,quiet,
    ⟨time,space.space,space.exit⟩,others⟩

end LeanC.Native.ArgumentHistory
