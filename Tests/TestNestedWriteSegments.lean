import Tests.TestNestedArgumentHistory
import Tests.TestCallerBoundary
import LeanC.Native.HeapCallStore
import Examples.SourceObjects

/-! Recover the ordered stores of direct-call arguments from the existing
argument partition, even when a producer makes nested calls. -/
namespace TestNestedWriteSegments
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource
open LeanC.Native.Heap.WriteThrough TestNestedArgumentHistory
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {g : genv} {s t last : state} {xs : History}
  {d : ScalarDecl} {b : block} {js : List Nat} {n : Nat}
  {f : function} {k : cont} {e : env} {le : temp_env} {m : mem}

/-- The producer's writes and return frame are independent of its step bound. -/
def Producer (g : genv) (d : ScalarDecl) (b : block) (js : List Nat)
    (ys : History) (v : val) (after : mem) : Prop :=
  Stores g d b ys js ∧
    ∃ pref tr frame, ys = pref ++ [(tr,state.Returnstate v frame after)] ∧
      ∀ x ∈ pref, depth frame ≤ level x.2

def Called (g : genv) (d : ScalarDecl) (b : block) (js : List Nat)
    (k : cont) (xs : History) : Prop :=
  Stores g d b xs js ∧ ∀ x ∈ xs.dropLast, depth k < level x.2

private theorem last_edge {mid tr tr' ys}
    (run : Actual xi g s (ys ++ [(tr,mid),(tr',t)]) last) : step1 xi g mid tr' t := by
  induction ys generalizing s with
  | nil => exact run.2.1
  | cons x _ ih => obtain ⟨_,_⟩ := x; exact ih run.2

variable {Rs : List Type} {rules : Rules Rs} {tick bound : RStore Rs} {size : Nat}
    {fd : fundef} {vs : List val} {id : ident} {dst : Option ident}
    {tys : List CompCert4Lean.Cfrontend.Ctypes.type} {ret : CompCert4Lean.Cfrontend.Ctypes.type}
    {args : List expr}

/-- The saved continuation is established by the actual final return
edge. No assumption of a straight-line body or silence is needed. -/
theorem recorded {P : History → val → mem → Prop} {Q : History → temp_env → mem → Prop}
    (unit : Tick rules tick size)
    (link : Resolves g e id fd tys ret) (values : ExactArgs g e le m args tys vs)
    (body : ReturnsRecorded rules bound size xi g fd vs m
      (fun ys v after => P ys v after ∧ Producer g d b js ys v after))
    (finish : ∀ ys v after, P ys v after →
      Q ((E0,.Callstate fd vs (.Kcall dst f e le k) m) ::
        (ys ++ [(E0,.State f .Sskip k e (set_opttemp dst v le) after)]))
        (set_opttemp dst v le) after) :
    ExecutesRecorded rules (invocationCost rules tick bound) size xi g f k e le m
      (callCode dst id tys ret args) (fun ys out after => Q ys out after ∧ Called g d b js k ys) := by
  let entered := state.Callstate fd vs (.Kcall dst f e le k) m
  let result := fun ys out after =>
    Q ys out after ∧ ∃ pre v, Producer g d b js pre v after ∧
      ys = (E0,entered) :: (pre ++ [(E0,state.State f .Sskip k e out after)])
  have call := ExecutesRecorded.call (fn := f) (k := k) (dst := dst) (result := result)
    unit link values body (fun ys v _ ok => ⟨finish _ _ _ ok.1,ys,v,ok.2,rfl⟩)
  apply Total.weaken (Total.record call)
  rintro _ _ ⟨path,⟨out,after,rfl,post,pre,v,⟨stores,pref,tr,frame,eq,safe⟩,rfl⟩,cost⟩
  refine ⟨⟨out,after,rfl,post,?_,?_⟩,cost⟩
  · exact .skip trivial (by simpa using stores.append (ys :=
      [(E0,state.State f .Sskip k e out after)]) (.skip trivial .nil))
  · subst pre
    rw [List.append_assoc] at path
    have edge := last_edge (ys := pref) path.2
    have dep : depth frame = depth k + 1 := by cases edge; rfl
    rw [← List.cons_append, List.dropLast_concat]
    intro x hx
    rcases List.mem_cons.mp hx with rfl | hx
    · exact Nat.le_refl _
    rcases List.mem_append.mp hx with h | h
    · exact Nat.le_trans (Nat.le_of_eq dep.symm) (safe x h)
    · cases List.mem_singleton.mp h
      exact Nat.le_of_eq dep.symm

private theorem capture {code : statement} {P : History → Prop}
    (run : ExecutesRecorded rules bound size xi g f k e le m code
      (fun ys _ _ => P ys ∧ Called g d b js k ys))
    (actual : Actual xi g (.State f code k e le m) xs last)
    (changed : state.State f code k e le m ≠ last) (down : level last ≤ depth k) :
    ∃ pre tail mid next, xs = pre ++ tail ∧ (P pre ∧ Called g d b js k pre) ∧
      Actual xi g (.State f code k e le m) pre (.State f .Sskip k e mid next) ∧
      Actual xi g (.State f .Sskip k e mid next) tail last := by
  rcases TestCallerBoundary.compare_path (Total.record run) actual with
    ⟨_,_,_,rfl,path,rest⟩ | ⟨rest,_,⟨path,⟨_,_,rfl,logged⟩,_⟩,more⟩
  · obtain ⟨path,⟨_,_,rfl,logged⟩,_⟩ := path
    exact ⟨_,_,_,_,rfl,logged,path,rest⟩
  · cases rest with
    | nil =>
      cases (show last = state.State .. from more)
      rw [List.append_nil] at logged path
      exact ⟨xs,[],_,_,(List.append_nil _).symm,logged,path,rfl⟩
    | cons y rest =>
      have safe := logged.2.2
      rw [List.dropLast_append_of_ne_nil (by simp)] at safe
      obtain ⟨tr,h⟩ := actual.endpoint.resolve_left changed
      exact False.elim (Nat.not_lt.mpr down (safe _ (List.mem_append_left _ h)))

private theorem inclusive (path : Actual xi g s xs t)
    (safe : ∀ x ∈ xs.dropLast, n < level x.2) (endDepth : n ≤ level t) :
    ∀ x ∈ xs, n ≤ level x.2 := by
  induction xs generalizing s with
  | nil => simp
  | cons x xs ih =>
    obtain ⟨tr,x⟩ := x
    by_cases empty : xs = []
    · subst xs
      cases (show x = t from path.2)
      intro y h
      cases List.mem_singleton.mp h
      exact endDepth
    rw [List.dropLast_cons_of_ne_nil empty] at safe
    intro y h
    rcases List.mem_cons.mp h with rfl | h
    · exact Nat.le_of_lt (safe _ (.head _))
    · exact ih path.2 (fun z hz => safe z (.tail _ hz)) y h

variable {I : Type u} {scope ts : List Type} {params : CVarScope ts}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {scale : I → Nat}
    {i : I}

/-- Evidence supplied by the direct-call implementation at each argument.
The converted value and observation must hold on the same run. -/
def Supported (g : genv) (d : ScalarDecl) (b : block) (i : I) (xi : ExternalCalls) (e : env)
    : {ts : List Type} → {params : CVarScope ts} →
      Arguments ctx extras scale params → List (List Nat) → Prop
  | _,_,.nil,[] => True
  | _,_,.cons head rest, js :: logs =>
    (∃ dst a args, head.code = .Scall dst a args) ∧
    (∀ f k le m, head.pre i xi g e le m →
      ExecutesRecorded (required extras) (withExtras head.base head.extra) (scale i)
        xi g f k e le m head.code
        (fun ys out after => (∃ x, head.post i le m (events ys) out after x) ∧
          Called g d b js k ys)) ∧
    Supported g d b i xi e rest logs
  | _,_,_,_ => False

/-- Each segment starts after the sequence entry and ends before the
transition to the remaining arguments. Only the history determines the
scope of each observation. -/
def Writes (g : genv) (d : ScalarDecl) (b : block) : History → List (List Nat) → Prop
  | _, [] => True
  | ys, js :: logs =>
    (followingCall ys).length + 2 < ys.length ∧
      Stores g d b (ys.tail.take (ys.length - (followingCall ys).length - 2)) js ∧
      Writes g d b (followingCall ys) logs

theorem Writes.unique {logs other : List (List Nat)} (l : Writes g d b xs logs)
    (r : Writes g d b xs other) (count : logs.length = other.length) : logs = other := by
  induction logs generalizing xs other with
  | nil => exact (List.length_eq_zero_iff.mp count.symm).symm
  | cons js logs ih =>
    cases other with
    | nil => cases count
    | cons head rest =>
      exact congr (congrArg List.cons (l.2.1.unique r.2.1)) (ih l.2.2 r.2.2 (Nat.succ.inj count))

/-- Test the cut independently of all later code. -/
theorem cons {a : expr} {as : List expr} {out : temp_env} {after : mem}
    {later : History} {logs : List (List Nat)}
    (path : Actual xi g (.State f (.Scall dst a as) k e le m) xs (.State f .Sskip k e out after))
    (logged : Called g d b js k xs) (tick resume : trace × state)
    (tail : Writes g d b later logs) :
    Writes g d b (tick :: (xs ++ resume :: later)) (js :: logs) := by
  have cut : followingCall (tick :: (xs ++ resume :: later)) = later := by
    obtain ⟨ys,v,after,rest,rfl,_,_,_,cut⟩ := call_boundary path later tick resume
    apply cut.mpr
    cases rest with
    | nil => rfl
    | cons y tail =>
      have safe := logged.2
      rw [List.dropLast_append_of_ne_nil (by simp),List.dropLast_cons_of_ne_nil (by simp)] at safe
      exact False.elim (Nat.lt_irrefl _ (safe _ (List.mem_append_right _ (.head _))))
  rw [Writes,cut]
  refine ⟨?_,?_,tail⟩
  · have nonempty : 0 < xs.length := by
      cases xs with
      | nil => cases (show state.State .. = state.State .. from path)
      | cons => exact Nat.succ_pos _
    simp only [List.length_cons,List.length_append]
    omega
  · rw [List.tail_cons]
    rw [show (tick :: (xs ++ resume :: later)).length - later.length - 2 = xs.length
      by simp; omega, List.take_left]
    exact logged.1

theorem observes {operands : Arguments ctx extras scale params} {code : statement}
    {logs : List (List Nat)} (cert : Supported g d b i xi e operands logs) :
    operands.Observes i xi g f k e code (fun ys => Writes g d b ys logs) := by
  induction operands generalizing logs with
  | nil =>
    cases logs with
    | nil => exact fun _ => trivial
    | cons => exact False.elim cert
  | cons head rest ih =>
    cases logs with
    | nil => exact False.elim cert
    | cons js logs =>
      obtain ⟨⟨dst,a,args,call⟩,run,supported⟩ := cert
      refine ⟨_,ih supported,?_⟩
      intro le m entry
      apply Total.weaken (Total.record (run f (.Kseq (rest.wrap code) k) le m entry))
      rintro first _ ⟨path,⟨mid,next,rfl,post,logged⟩,cost⟩
      refine ⟨⟨mid,next,rfl,post,?_⟩,cost⟩
      rw [call] at path
      exact fun _ later => cons path logged _ _ later

/-- Attach the uniquely observed logs to the *existing* execution,
retaining its consumer postcondition, partition and all context rules. -/
theorem execute {ops : Arguments ctx extras scale params} {code : statement}
    {base : RStore [StepCost, Storage]} {more : RStore ctx.rs} {Q : Post} {logs : List (List Nat)}
    (cert : Supported g d b i xi e ops logs)
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (scale i))
    (ready : ops.Ready i xi g e le m)
    (finish : ∀ tr last after vs, ops.Eval i le m tr last after vs →
      Executes (required extras) (withExtras base more) (scale i) xi g f k e last after code
        (fun rest => Q (CompCert4Lean.Common.Events.Eapp tr rest))) :
    (required extras).Guarantees (withExtras (ops.bounds base) (ops.extra more))
      (scale i) xi g (.State f (ops.wrap code) k e le m) fun xs last =>
        (∃ out after, last = .State f .Sskip k e out after ∧ Q (events xs) out after) ∧
        ops.Segments i xi g f k e le m code xs last ∧
        ∀ other : List (List Nat), other.length = logs.length → (Writes g d b xs other ↔ other = logs) := by
  apply Total.weaken (Arguments.executeObserved (observes cert) tick ready finish)
  rintro xs last ⟨⟨out,parts,log⟩,cost⟩
  exact ⟨⟨out,parts,fun other count => ⟨fun h => h.unique log count,fun h => h.symm ▸ log⟩⟩,cost⟩

namespace Trial
open LeanC.Native.Static Examples.CopyIndex LeanC.Clight.IntegerModel
abbrev cell := ScalarDecl.integer (.fixed .u16)
abbrev table := poolId 1 0
abbrev writer := poolId 1 1
abbrev invoke := callCode none writer [] (intType .s32) []
abbrev reading := integerLiteral .s32 0
abbrev wrapper := Main.functionOf [] (.Ssequence invoke (.Sreturn (some reading)))

abbrev entry := poolId 1 2
def programOfTrial : program :=
  {Copy.linked 1 ready.admitted with
    prog_defs := [(table,.Gvar (global lit.source)),
      (writer,.Gfun (.Internal (Copy.fn ready.admitted table))),
      (entry,.Gfun (.Internal wrapper))], prog_main := entry}

abbrev ge := globalenv programOfTrial
abbrev init m b := Initialized ge table lit.source m b
theorem unique_names : ((image programOfTrial).prog_defs.map Prod.fst).Nodup := by
  change [table,writer,entry].Nodup
  decide

theorem link : Resolves ge empty_env writer (.Internal (Copy.fn ready.admitted table))
    [] (intType .s32) := resolvesFunction unique_names (.tail _ (.head _)) rfl

/-- This particular straight-line trial also checks the exact duration.
Neither the call rule nor the argument rule uses this fact. -/
def result (b : block) (ys : History) (v : val) (after : mem) :=
  (ys.length + 2 = 13 ∧ v = intValue .s32 0) ∧ Producer ge cell b [2] ys v after

theorem inner (live : init m b) (xi : ExternalCalls) :
    ReturnsRecorded standard (Copy.bodyCost copy standard oneStepCosts) 0 xi ge
      (.Internal (Copy.fn ready.admitted table)) [] m
      (fun ys v after => ys.length + 2 = 7 ∧ Producer ge cell b [2] ys v after) := by
  intro frame fixed
  have run := Copy.returns (ctx := constantContext slots) ready.admitted .nil
    (standard_tick 0) live xi frame fixed
  apply Total.weaken (Total.record run)
  rintro xs _ ⟨path,⟨v,after,rfl,out⟩,cost⟩
  refine ⟨⟨v,after,rfl,?_⟩,cost⟩
  have len : xs.length ≤ 5 := cost.1
  have records := (WriteHistory.segment_iff ready.admitted live fixed (by intro h; exact h)
    path _).mpr rfl
  obtain ⟨inside,w,m',tail,eq,within,path',suffix,log⟩ := records
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := inside
  · cases path'.1
  obtain ⟨edge,more⟩ := path'
  unfold Copy.fn at edge
  obtain ⟨rfl,rfl⟩ := (Main.enter _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · cases more.1
  obtain ⟨edge,more⟩ := more
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,us⟩ := zs
  · cases more.1
  obtain ⟨edge,more⟩ := more
  cases edge
  obtain _ | ⟨⟨tr,t⟩,vs⟩ := us
  · cases more.1
  obtain ⟨edge,more⟩ := more
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp edge
  subst xs
  simp only [List.length_append,List.length_cons] at len
  have h : vs = [] ∧ tail = [] :=
    ⟨List.length_eq_zero_iff.mp (by omega),List.length_eq_zero_iff.mp (by omega)⟩
  obtain ⟨rfl,rfl⟩ := h
  cases (show state.Returnstate w frame m' = state.Returnstate v frame after from suffix)
  refine ⟨rfl,?_,_,_,_,rfl,?_⟩
  · obtain ⟨j,rest,off,value,heq,loc,addr,store,_⟩ := log
    have jeq : dst = j := (List.cons.inj heq).1
    subst j
    rw [addr] at store
    exact .skip trivial (.write loc addr store (.skip trivial (.skip trivial (.skip trivial .nil))))
  intro x hx
  simp only [List.mem_cons,List.not_mem_nil,or_false] at hx
  rcases hx with rfl | rfl | rfl | rfl <;> exact Nat.le_refl _

/-- The outer call invokes the admitted single-copy producer. Its four
framing transitions leave the nested write visible to its own caller. -/
theorem outer (live : init m b) (xi : ExternalCalls) :
    ReturnsRecorded standard (costs ⟨fun _ => 11⟩ CResource.zero CResource.zero) 0 xi ge
      (.Internal wrapper) [] m (result b) := by
  have call := fun (f : function) (k : cont) => recorded (f := f) (k := k) (dst := none)
    (le := create_undef_temps []) (standard_tick 0) link
    (P := fun ys _ _ => ys.length + 2 = 7) (Q := fun ys _ _ => ys.length = 7)
    ExactArgs.nil (inner live xi) (fun _ _ _ h => by simpa using h)
  have old : Returns standard (costs ⟨fun _ => 11⟩ CResource.zero CResource.zero)
      0 xi ge (.Internal wrapper) [] m (fun _ v _ => v = intValue .s32 0) := by
    apply Returns.afterStatement (bound := invocationCost standard pureCosts
        (Copy.bodyCost copy standard oneStepCosts)) (post := fun _ _ _ => True) (standard_tick 0)
    · intro fn c
      apply Total.weaken (call fn c)
      rintro _ _ ⟨⟨_,_,done,_⟩,cost⟩
      exact ⟨⟨_,_,done,trivial⟩,cost⟩
    · intro tr out after _
      exact ⟨_,_,integerLiteral_exact .s32 0,rfl,rfl⟩
  intro frame fixed
  apply Total.weaken (Total.record (old frame fixed))
  rintro xs _ ⟨path,⟨v,after,rfl,value⟩,cost⟩
  refine ⟨⟨v,after,rfl,?_⟩,cost⟩
  have len : xs.length ≤ 11 := cost.1
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
  · cases (show state.Callstate .. = state.Returnstate .. from path)
  obtain ⟨edge,more⟩ := path
  obtain ⟨rfl,rfl⟩ := (Main.enter _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · cases (show state.State .. = state.Returnstate .. from more)
  obtain ⟨edge,more⟩ := more
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp edge
  obtain ⟨pre,tail,mid,next,rfl,⟨steps,stores,safe⟩,nested,remaining⟩ := capture
    (call _ _) more (by intro same; cases same) (Nat.le_refl _)
  obtain _ | ⟨⟨tr,t⟩,tail⟩ := tail
  · cases (show state.State .. = state.Returnstate .. from remaining)
  obtain ⟨edge,remaining⟩ := remaining
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,tail⟩ := tail
  · cases (show state.State .. = state.Returnstate .. from remaining)
  simp only [List.length_append,List.length_cons] at len
  have : tail = [] := List.length_eq_zero_iff.mp (by omega)
  subst tail
  cases (show t = state.Returnstate v frame after from remaining.2)
  refine ⟨⟨by simp [steps],value⟩,.skip trivial (.skip trivial ?_),?_⟩
  · exact (List.append_nil [2]) ▸ stores.append (.skip trivial (.skip trivial .nil))
  · refine ⟨_ :: _ :: (pre ++ [_]),tr,frame,by simp; exact ⟨rfl,rfl,rfl⟩,?_⟩
    intro x hx
    simp only [List.mem_cons,List.mem_append,List.not_mem_nil,or_false] at hx
    rcases hx with rfl | rfl | h | rfl
    · exact Nat.le_refl _
    · exact Nat.le_refl _
    · exact inclusive nested safe (Nat.le_refl _) x h
    · exact Nat.le_refl _

open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.AST (prog_defmap_norepet)

/-- The table, the writer and the calling function are installed
together. The eleven-step body produces a thirteen-step direct call.
The cap is chosen before applying the call rule and may be arbitrarily
loose. The nested writer contributes the single physical destination 2. -/
theorem nested :
    ∃ m b, Genv.init_mem (image programOfTrial) = some m ∧ init m b ∧
      initial_state programOfTrial (.Callstate (.Internal wrapper) [] .Kstop m) ∧
      ∀ xi f k le dst cap, 13 ≤ cap →
        let s := state.State f (callCode dst entry [] (intType .s32) []) k empty_env le m
        Total xi ge s fun xs t =>
          Actual xi ge s xs t ∧ xs.length = 13 ∧
          (∃ after, t = .State f .Sskip k empty_env (set_opttemp dst (intValue .s32 0) le) after) ∧
          Called ge cell b [2] k xs ∧
          (∀ js, Stores ge cell b xs js ↔ js = [2]) ∧
          Budget s xs t cap 0 0 ∧
          ∀ tick resume later, Writes ge cell b (tick :: (xs ++ resume :: later)) [[2]] := by
  obtain ⟨m,initMem⟩ := init_exists programOfTrial (by
    intro id v here
    cases here with
    | head => exact ⟨lit.source,rfl⟩
    | tail _ tail =>
      cases tail with
      | tail _ tail =>
        cases tail with
        | tail _ empty => cases empty)
  have tableInstalled : Installed programOfTrial table lit.source :=
    prog_defmap_norepet _ _ (image programOfTrial) _ _ (Parameters.norepet unique_names) (.head _)
  obtain ⟨b,live⟩ := global_initialized tableInstalled initMem
  have installed : (entry,.Gfun (.Internal wrapper)) ∈ (image programOfTrial).prog_defs :=
    .tail _ (.tail _ (.head _))
  have found : Resolves ge empty_env entry (.Internal wrapper) [] (intType .s32) :=
    resolvesFunction unique_names installed rfl
  obtain ⟨block,sym,defn⟩ := (Genv.find_def_symbol _ _ (image programOfTrial) _ _).mp
    (prog_defmap_norepet _ _ (image programOfTrial) _ _ (Parameters.norepet unique_names) installed)
  refine ⟨m,b,initMem,live,.intro block _ _ initMem sym
    ((Genv.find_funct_ptr_iff _ _ _ _ _).mpr defn) rfl,?_⟩
  intro xi f k le dst cap large s
  have relaxed : ReturnsRecorded standard (costs ⟨fun _ => cap - 2⟩ CResource.zero CResource.zero)
      0 xi ge (.Internal wrapper) [] m (result b) := by
    intro frame fixed
    apply Total.weaken (outer live xi frame fixed)
    rintro xs _ ⟨out,steps,space⟩
    have len : xs.length ≤ 11 := steps
    exact ⟨out,show xs.length ≤ cap - 2 by omega,space⟩
  apply Total.weaken (Total.record (recorded (f := f) (k := k) (le := le) (dst := dst)
    (P := fun ys v _ => ys.length + 2 = 13 ∧ v = intValue .s32 0)
    (Q := fun ys out _ => ys.length = 13 ∧ out = set_opttemp dst (intValue .s32 0) le)
    (standard_tick 0) found ExactArgs.nil relaxed (by
      rintro _ _ _ ⟨n,rfl⟩
      exact ⟨by simpa using n,rfl⟩)))
  rintro xs t ⟨path,⟨_,_,rfl,⟨len,rfl⟩,logged⟩,cost⟩
  have steps : xs.length ≤ 1 + (cap - 2 + 1) := cost.1
  exact ⟨path,len,⟨_,rfl⟩,logged,fun js => ⟨fun h => h.unique logged.1,fun h => h.symm ▸ logged.1⟩,
    ⟨Nat.le_trans steps (by omega),cost.2.1.space,cost.2.1.exit⟩,
    fun tick resume _ => cons path logged tick resume trivial⟩

end Trial
end TestNestedWriteSegments
