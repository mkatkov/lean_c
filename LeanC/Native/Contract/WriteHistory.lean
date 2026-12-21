import LeanC.Native.Contract.View

/-! Identify the physical destinations of the assignments in an actual
Clight call. The observation uses the lvalue in each visited state and
the successor memory, even when the stored value was already there. -/
namespace LeanC.Native.WriteHistory
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Static LeanC.Native.Resource LeanC.Contracts LeanC.Contracts.Table
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (zOfInt intOfZ intOfZ_zOfInt)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {lit : CheckedStaticLiteral} {ge : genv} {b : block}
  {xi : ExternalCalls} {id : ident}

/-- Observe assignments in a history independently of the source body.
Each lvalue must resolve uniquely to the indicated table cell, and storing
there must produce the actual successor memory. -/
def Records (ge : genv) (lit : CheckedStaticLiteral) (b : block) :
    state → History → List (Cell lit) → Prop
  | _, [], js => js = []
  | .State _ (.Sassign lhs _) _ e le m, (_,next)::xs, js =>
    ∃ j rest off value, js = j :: rest ∧
      ExactLocation ge e le m lhs b off .Full ∧
      Ptrofs.unsigned off = zOfInt (offset lit.source j.val) ∧
      Mem.store (chunk (literalKind lit.source.form)) m b (Ptrofs.unsigned off) value =
        some (memoryOf next) ∧
      Records ge lit b next xs rest
  | _, (_,next)::xs, js => Records ge lit b next xs js

private theorem unique {st : state} {xs : History} {a d : List (Cell lit)}
    (l : Records ge lit b st xs a) (r : Records ge lit b st xs d) : a = d := by
  induction xs generalizing st a d with
  | nil => exact Eq.trans l (Eq.symm r)
  | cons x xs ih =>
    obtain ⟨tr,t⟩ := x
    cases st with
    | Callstate | Returnstate => exact ih (st := t) l r
    | State _ code _ _ _ _ =>
      cases code <;> try exact ih (st := t) l r
      obtain ⟨i,us,o,_,rfl,h,eq,_,p⟩ := l
      obtain ⟨j,vs,v,_,rfl,h',eq',_,q⟩ := r
      obtain ⟨_,rfl,_⟩ := (h _ _ _).mp ((h' _ _ _).mpr ⟨rfl,rfl,rfl⟩)
      have same := congrArg intOfZ (eq.symm.trans eq')
      rw [intOfZ_zOfInt,intOfZ_zOfInt] at same
      have pos := (element_layout ge.genv_cenv (literalKind lit.source.form) 0).positive
      have ij : i = j := Fin.ext (Int.ofNat_inj.mp (Int.eq_of_mul_eq_mul_left (Int.ne_of_gt pos) same))
      exact congr (congrArg List.cons ij) (ih p q)

variable {update : Contents lit → Contents lit} {observe : Contents lit → Int}
  {s : Contents lit} {m : mem} {xs : History} {v : val} {after : mem}

/-- Only states in the current call frame can occur before this writer
returns. In particular, no earlier Returnstate is allowed. -/
def Within (frame : cont) : state → Prop
  | .State _ _ k _ _ _ => call_cont k = frame
  | .Callstate _ _ k _ => k = frame
  | .Returnstate .. => False

/-- Split the actual history at the first return. The suffix may resume
the caller, store into the same block or invoke the same body again.
Only the prefix through the return contributes to this observation. -/
def Segment (xi : ExternalCalls) (ge : genv) (lit : CheckedStaticLiteral) (b : block)
    (frame : cont) (start : state) (xs : History) (last : state) (js : List (Cell lit)) : Prop :=
  ∃ (inside : History) (v : val) (after : mem) (tail : History),
    let ret := state.Returnstate v frame after
    xs = inside ++ (E0,ret) :: tail ∧
    (∀ x ∈ inside, Within frame x.2) ∧
    Actual xi ge start (inside ++ [(E0,ret)]) ret ∧
    Actual xi ge ret tail last ∧
    Records ge lit b start (inside ++ [(E0,ret)]) js

variable {frame : cont} {start last : state} {js : List (Cell lit)}

private theorem Segment.prepend {mid : state} {more : List (Cell lit)}
    (edge : step1 xi ge start E0 mid) (here : Within frame mid)
    (next : Segment xi ge lit b frame mid xs last js)
    (keep : ∀ ys, Records ge lit b mid ys js →
      Records ge lit b start ((E0,mid)::ys) more) :
    Segment xi ge lit b frame start ((E0,mid)::xs) last more := by
  obtain ⟨ys,v,m,zs,rfl,inside,path,tail,log⟩ := next
  refine ⟨(E0,mid)::ys,v,m,zs,rfl,?_,⟨edge,path⟩,tail,keep _ log⟩
  intro x hx
  rcases List.mem_cons.mp hx with rfl | h
  · exact here
  · exact inside x h

/-- Even if the caller later returns through the same continuation,
two such splits cannot assign different writes to the first call. -/
theorem Segment.unique {other : List (Cell lit)}
    (l : Segment xi ge lit b frame start xs last js)
    (r : Segment xi ge lit b frame start xs last other) : js = other := by
  obtain ⟨as,v,m,tail,rfl,left,_,_,one⟩ := l
  obtain ⟨bs,w,n,rest,eq,right,_,_,two⟩ := r
  have same : as = bs := by
    rcases List.append_eq_append_iff.mp eq with ⟨t,rfl,h⟩ | ⟨t,rfl,h⟩
    · cases t with
      | nil => simp
      | cons x t =>
        cases h
        exact False.elim (right _ (List.mem_append_right _ (.head _)))
    · cases t with
      | nil => simp
      | cons x t =>
        cases h
        exact False.elim (left _ (List.mem_append_right _ (.head _)))
  subst bs
  cases List.append_cancel_left eq
  exact WriteHistory.unique one two

private theorem outside {st : state} (out : ¬ Within frame last) (path : Actual xi ge st [] last)
    (here : Within frame st) : False :=
  out ((show st = last from path) ▸ here)

/-- Invert a completed run through the existing fold. The continuation
gets the updated table in the exact memory reached by the last store. -/
private theorem segment (action : SequentialProcess (Write lit) update)
    (emit : ∀ {u}, Write lit u → statement)
    (shape : ∀ src dst, emit (.copy src dst) =
      .Sassign (indexCode id lit.source dst) (indexCode id lit.source src))
    (writable : lit.source.form ≠ .stringStorage)
    (init : Initialized ge id lit.source m b s)
    {fn : function} {k : cont} {le : temp_env} {rest : List (Cell lit)}
    (same : call_cont k = frame) (out : ¬ Within frame last)
    (path : Actual xi ge (.State fn (action.fold emit .Ssequence) k empty_env le m)
      xs last)
    (suffix : ∀ m' ys, Initialized ge id lit.source m' b (update s) →
      Actual xi ge (.State fn .Sskip k empty_env le m') ys last →
      Segment xi ge lit b frame (.State fn .Sskip k empty_env le m') ys last rest) :
    Segment xi ge lit b frame (.State fn (action.fold emit .Ssequence) k empty_env le m) xs last
      (destinations action ++ rest) := by
  induction action generalizing s m k xs rest with
  | one op =>
    cases op with
    | copy src dst =>
      rw [SequentialProcess.fold,shape] at path ⊢
      obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
      · exact (outside out path same).elim
      obtain ⟨edge,tail⟩ := path
      have arg := (index_current (le := le) lit init (PTree.gempty _ _) src rfl
        (integerLiteral_exact .u64 src.val)).2.2
      obtain ⟨unsigned,loc,_⟩ := index_current (le := le) lit init (PTree.gempty _ _) dst rfl
        (integerLiteral_exact .u64 dst.val)
      obtain ⟨mid,write,next⟩ := init.store writable dst (init.range src)
      have cast := int_cast _ (literalKind lit.source.form) (init.range src) m
      rw [convert_preserves (init.range src)] at cast
      have step := Heap.assign_step loc (element_layout ge.genv_cenv (literalKind lit.source.form) 0).mode
        arg cast (after := mid) (by rw [unsigned]; exact write) xi fn k
      obtain ⟨rfl,rfl⟩ := (step _ _).mp edge
      refine Segment.prepend edge same (suffix _ _ next tail) ?_
      intro ys log
      refine ⟨dst,rest,_,intValue (literalKind lit.source.form) (s src),rfl,loc,unsigned,?_,log⟩
      rw [unsigned]
      exact write
  | seq a d left right =>
    rw [SequentialProcess.fold] at path ⊢
    obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
    · exact (outside out path same).elim
    obtain ⟨edge,tail⟩ := path
    obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp edge
    change Segment _ _ _ _ _ _ _ _ ((destinations a ++ destinations d) ++ rest)
    rw [List.append_assoc]
    refine Segment.prepend edge same (left (k := .Kseq _ k) init same tail ?_) (fun _ h => h)
    intro mid zs next more
    obtain _ | ⟨⟨tr,t⟩,ws⟩ := zs
    · exact (outside out more same).elim
    obtain ⟨step,finish⟩ := more
    obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp step
    exact Segment.prepend step same (right next same finish suffix) (fun _ h => h)

variable {body : Returning lit update observe} {need : SourceRequirement}

private theorem returned {fn : function} {le : temp_env} {result : expr}
    (fixed : call_cont frame = frame) (out : ¬ Within frame last)
    (path : Actual xi ge (.State fn .Sskip (.Kseq (.Sreturn (some result)) frame)
      empty_env le m) xs last) :
    Segment xi ge lit b frame (.State fn .Sskip (.Kseq (.Sreturn (some result)) frame)
      empty_env le m) xs last [] := by
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
  · exact (outside out path fixed).elim
  obtain ⟨edge,tail⟩ := path
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · exact (outside out tail fixed).elim
  obtain ⟨step,more⟩ := tail
  have exit : ∃ v after, tr = E0 ∧ t = .Returnstate v frame after := by
    cases step with
    | step_return_1 => rw [fixed]; exact ⟨_,_,rfl,rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch =>
      rename_i bad
      rcases bad with h | h <;> cases h
  obtain ⟨v,after,rfl,rfl⟩ := exit
  refine ⟨[(E0,_)],v,after,zs,rfl,?_,⟨edge,step,rfl⟩,more,rfl⟩
  intro x hx
  obtain rfl := List.mem_singleton.mp hx
  exact fixed

/-- Any actual path leaving the frame has a unique initial writer
segment, for both standalone calls and arbitrary caller continuations. -/
theorem segment_iff (ready : Admitted body need) (init : Initialized ge id lit.source m b s)
    (fixed : call_cont frame = frame) (out : ¬ Within frame last)
    (path : Actual xi ge (.Callstate (.Internal (Copy.fn ready id)) [] frame m) xs last)
    (js : List (Cell lit)) :
    Segment xi ge lit b frame (.Callstate (.Internal (Copy.fn ready id)) [] frame m) xs last js ↔
      js = destinations body.action := by
  suffices h : Segment xi ge lit b frame (.Callstate (.Internal (Copy.fn ready id)) [] frame m)
      xs last (destinations body.action) from ⟨fun r => r.unique h,fun eq => eq.symm ▸ h⟩
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
  · exact (outside out path rfl).elim
  obtain ⟨edge,tail⟩ := path
  unfold Copy.fn at edge
  obtain ⟨rfl,rfl⟩ := (Main.enter _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · exact (outside out tail fixed).elim
  obtain ⟨step,more⟩ := tail
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp step
  have done := segment (k := .Kseq (.Sreturn (some _)) frame) body.action _ (fun _ _ => rfl) ready.writable init fixed out more
    (fun _ _ _ finish => returned (b := b) fixed out finish)
  rw [List.append_nil] at done
  exact Segment.prepend edge fixed (Segment.prepend step fixed done (fun _ h => h)) (fun _ h => h)

/-- Every actual terminating invocation of the admitted function records
exactly the source destinations. No history is supplied by the caller. -/
theorem records_iff (ready : Admitted body need) (init : Initialized ge id lit.source m b s)
    (path : Actual xi ge (.Callstate (.Internal (Copy.fn ready id)) [] .Kstop m) xs
      (.Returnstate v .Kstop after)) (js : List (Cell lit)) :
    Records ge lit b (.Callstate (.Internal (Copy.fn ready id)) [] .Kstop m) xs js ↔
      js = destinations body.action := by
  suffices h : Records ge lit b (.Callstate (.Internal (Copy.fn ready id)) [] .Kstop m) xs
      (destinations body.action) from ⟨fun r => unique r h,fun eq => eq.symm ▸ h⟩
  have run := (segment_iff (frame := .Kstop) (last := .Returnstate v .Kstop after) ready init rfl (fun h => h) path _).mpr rfl
  obtain ⟨ys,w,n,tail,rfl,_,_,suffix,log⟩ := run
  cases tail with
  | nil => exact log
  | cons x rest =>
    obtain ⟨_,_⟩ := x
    cases suffix.1

open CompCert4Lean.Common.Smallstep (starN)

/-- Recover all intermediate states of an ordinary finite execution. -/
private theorem recorded {n : Nat} {start stop : state} {tr}
    (run : starN (step1 xi) ge n start tr stop) :
    ∃ ys, Actual xi ge start ys stop := by
  induction run with
  | refl => exact ⟨[],rfl⟩
  | step _ _ _ _ mid _ _ edge _ _ ih =>
    obtain ⟨ys,rest⟩ := ih
    exact ⟨(_,mid)::ys,edge,rest⟩

private theorem forget {start stop : state} (path : Actual xi ge start xs stop) :
    starN (step1 xi) ge xs.length start (events xs) stop := by
  induction xs generalizing start with
  | nil =>
    change start = stop at path
    exact path ▸ starN.refl _
  | cons x xs ih =>
    obtain ⟨tr,mid⟩ := x
    exact .step _ _ _ _ _ _ _ path.1 (ih path.2) rfl

/-- Decode the physical table, result and ordered assignment destinations
from an actual run of the linked function. No source history is assumed. -/
def observed (ready : Admitted body need) (slots : Nat) (xi : ExternalCalls)
    (pre : Contents lit → Prop) : TableRun lit → Prop :=
  let g := globalenv (Copy.linked slots ready)
  let id := poolId slots 0
  fun r => pre r.initial ∧ InRange .s32 r.result ∧ ∃ m after xs,
    Initialized g id lit.source m (tempId 0) r.initial ∧
    Actual xi g (.Callstate (.Internal (Copy.fn ready id)) [] .Kstop m) xs
      (.Returnstate (intValue .s32 r.result) .Kstop after) ∧
    Initialized g id lit.source after (tempId 0) r.final ∧
    Records g lit (tempId 0) (.Callstate (.Internal (Copy.fn ready id)) [] .Kstop m) xs r.history

theorem exact_history (ready : Admitted body need) (slots : Nat) (xi : ExternalCalls)
    (pre : Contents lit → Prop) (valid : ∀ s, pre s → Valid lit s) :
    observed ready slots xi pre = runs body pre := by
  funext r
  apply propext
  constructor
  · rintro ⟨allowed,range,m,after,xs,init,path,last,log⟩
    have earlier : ContractView.observed ready slots xi pre
        ⟨(),r.initial,r.result,r.final,events xs⟩ :=
      ⟨allowed,range,m,after,xs.length,init,forget path,last⟩
    rw [ContractView.exact_view _ _ _ _ valid] at earlier
    obtain ⟨_,⟨s,hs,eq⟩,_⟩ := earlier
    obtain ⟨_,a,d,c,_⟩ := Run.mk.inj eq
    refine ⟨s,hs,?_⟩
    have order := (records_iff ready init path _).mp log
    cases r
    exact Run.mk.injEq .. |>.mpr ⟨rfl,a,d,c,order.symm⟩
  · intro source
    have earlier : ContractView.project (runs body pre)
        ⟨(),r.initial,r.result,r.final,E0⟩ :=
      ⟨r.history,source,rfl⟩
    rw [← ContractView.exact_view ready slots xi pre valid] at earlier
    obtain ⟨hs,range,m,after,_,init,path,last⟩ := earlier
    obtain ⟨xs,actual⟩ := recorded path
    refine ⟨hs,range,m,after,xs,init,actual,last,(records_iff ready init actual _).mpr ?_⟩
    obtain ⟨_,_,eq⟩ := source
    exact (congrArg Run.history eq).symm

/-- Any extension of the source table contract now transfers to the
decoded behavior of its linked implementation, including comparisons
between runs. The quantitative bounds remain source charges. -/
theorem registered {p : CProgram.{0}} {slot : Nat} {ctx : DraftCtx} {c : TableContract lit}
    {ready : Admitted body ctx.requiresCost}
    (found : programFindFunc p slot = some (.withSteps body ready))
    (pub : CFunc.VerifiedSteps.Published p slot ctx c) (slots : Nat) (xi : ExternalCalls) :
    Holds c writes (observed ready slots xi (c.requires ()))
      (body.time Write.assignment Observe.expression) (body.cells Write.assignment Observe.expression) := by
  have h := (CFunc.VerifiedSteps.published_iff (ctx := ctx) found).mp pub
  rw [exact_history _ _ _ _ h.valid]
  exact h.checked.toHolds

end LeanC.Native.WriteHistory
