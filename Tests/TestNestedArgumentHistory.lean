import LeanC.Native.Contract.ArgumentHistory
import Examples.AllocationOperands
import LeanC.Native.CertifiedComplexity

/-! Test argument boundaries at a nested call. Can the saved continuation
single out the outer return on the recorded path? The first-return observer
for straight-line producers would also accept a nested callee's return. -/
namespace TestNestedArgumentHistory
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Native.ArgumentHistory
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def depth : cont → Nat
  | .Kstop => 0
  | .Kseq _ k | .Kloop1 _ _ k | .Kloop2 _ _ k | .Kswitch k => depth k
  | .Kcall _ _ _ _ k => depth k + 1

/-- A particular saved caller frame stays present through nested calls. -/
def Live (frame : cont) : cont → Prop
  | .Kstop => False
  | .Kseq _ k | .Kloop1 _ _ k | .Kloop2 _ _ k | .Kswitch k => Live frame k
  | .Kcall dst f e le k => .Kcall dst f e le k = frame ∨ Live frame k

private theorem Live.le {frame k : cont} (h : Live frame k) : depth frame ≤ depth k := by
  induction k <;> simp_all [Live,depth]
  rcases h with rfl | h
  · simp [depth]
  · exact Nat.le_succ_of_le (by apply_assumption; assumption)

private theorem Live.trim {frame k : cont} (h : Live frame k) : Live frame (call_cont k) := by
  induction k <;> simp_all [Live,call_cont]

mutual
private theorem live_label {frame : cont} {lbl : label} (s : statement) {k k' : cont}
    {t : statement} (h : Live frame k) (found : find_label lbl s k = some (t,k')) :
    Live frame k' := by
  cases s <;> simp only [find_label] at found
  all_goals try contradiction
  case Ssequence a b =>
    split at found
    · rename_i x y
      cases found
      exact live_label a (k := .Kseq b k) h y
    · exact live_label b h found
  case Sifthenelse _ a b =>
    split at found
    · rename_i x y
      cases found
      exact live_label a h y
    · exact live_label b h found
  case Sloop a b =>
    split at found
    · rename_i x y
      cases found
      exact live_label a (k := .Kloop1 a b k) h y
    · exact live_label b (k := .Kloop2 a b k) h found
  case Sswitch _ cs => exact live_cases cs (k := .Kswitch k) h found
  case Slabel _ a =>
    split at found
    · cases found; exact h
    · exact live_label a h found

private theorem live_cases {frame : cont} {lbl : label} (cs : labeled_statements) {k k' : cont}
    {t : statement} (h : Live frame k) (found : find_label_ls lbl cs k = some (t,k')) :
    Live frame k' := by
  cases cs <;> simp only [find_label_ls] at found
  case LSnil => contradiction
  case LScons _ a b =>
    split at found
    · rename_i x y
      cases found
      exact live_label a (k := .Kseq (seq_of_labeled_statement b) k) h y
    · exact live_cases b h found
end

def Active (frame : cont) : state → Prop
  | .State _ _ k _ _ _ | .Callstate _ _ k _ | .Returnstate _ k _ => Live frame k

variable {xi : ExternalCalls} {g : genv} {s t last : state} {xs : History}
    {frame : cont} {tr : trace}

/-- Dropping a saved frame requires a return to that very caller. -/
private theorem pop (h : Active frame s) (edge : step1 xi g s tr t) :
    Active frame t ∨ ∃ v m, s = .Returnstate v frame m := by
  cases edge <;> simp only [Active] at *
  case step_call => exact .inl (Or.inr h)
  case step_goto found => exact .inl (live_label _ h.trim found)
  case step_returnstate =>
    rcases h with eq | inside
    · exact .inr ⟨_,_,by rw [eq]⟩
    · exact .inl inside
  all_goals first | exact .inl h | exact .inl h.trim

def level : state → Nat
  | .State _ _ k _ _ _ | .Callstate _ _ k _ | .Returnstate _ k _ => depth k

private theorem Active.le (h : Active frame s) : depth frame ≤ level s := by
  cases s <;> exact Live.le h

/-- The first successor at the caller's depth is the resumption of
the saved caller, regardless of control flow inside the callee. -/
def resumed (n : Nat) : History → History
  | [] => []
  | (_,t) :: tail => if level t < n then tail else resumed n tail

variable {dst : Option ident} {f : function} {e : env} {le : temp_env} {k : cont}

theorem first_pop (h : Active (.Kcall dst f e le k) s)
    (path : Actual xi g s xs last) (away : ¬ Active (.Kcall dst f e le k) last) :
    ∃ pref v m tail,
      let frame := cont.Kcall dst f e le k
      let back := state.State f .Sskip k e (set_opttemp dst v le) m
      xs = pref ++ (E0,back) :: tail ∧
      Actual xi g s pref (.Returnstate v frame m) ∧
      (∀ x ∈ pref, Active frame x.2) ∧
      Actual xi g back tail last ∧
      ∀ extra, resumed (depth frame) (xs ++ extra) = tail ++ extra := by
  induction xs generalizing s with
  | nil => exact False.elim (away ((show s = last from path) ▸ h))
  | cons pair xs ih =>
    obtain ⟨tr,t⟩ := pair
    obtain ⟨edge,more⟩ := path
    rcases pop h edge with live | ⟨v,m,rfl⟩
    · obtain ⟨pref,v,m,tail,eq,run,active,post,cut⟩ := ih live more
      refine ⟨(tr,t) :: pref,v,m,tail,congrArg _ eq,⟨edge,run⟩,?_,post,?_⟩
      · intro x hx
        rcases List.mem_cons.mp hx with rfl | mem
        · exact live
        · exact active _ mem
      · intro extra
        rw [List.cons_append,resumed,ite_eq_right (Nat.not_lt.mpr live.le),cut]
    · cases edge
      exact ⟨[],v,m,xs,rfl,rfl,by simp,more,fun extra => by
        simp [resumed,level,depth]⟩

/-- Read the depth from dispatch and skip the transition that resumes
the enclosing sequence. No source syntax, budget, or expected log. -/
def followingCall : History → History
  | _ :: (_, .Callstate _ _ frame _) :: body => (resumed (depth frame) body).drop 1
  | _ => []

/-- A call reaches the end of its argument when the caller resumes.
An endpoint alone could include a later visit to that same statement.
Keep the number of such additional steps visible. -/
theorem call_boundary {a : expr} {args : List expr} {m after : mem}
    {mid : temp_env} {first : History}
    (path : Actual xi g (.State f (.Scall dst a args) k e le m)
      first (.State f .Sskip k e mid after)) (later : History) (tick resume : trace × state) :
    ∃ ys v next tail,
      let frame := cont.Kcall dst f e le k
      let back := state.State f .Sskip k e (set_opttemp dst v le) next
      first = ys ++ (E0,back) :: tail ∧
      Actual xi g (.State f (.Scall dst a args) k e le m) ys (.Returnstate v frame next) ∧
      (∀ x ∈ ys, Active frame x.2) ∧
      Actual xi g back tail (.State f .Sskip k e mid after) ∧
      (followingCall (tick :: (first ++ resume :: later)) = later ↔ tail = []) := by
  obtain _ | ⟨⟨tr,t⟩,more⟩ := first
  · cases (show state.State .. = state.State .. from path)
  obtain ⟨edge,path⟩ := path
  have firstEdge := edge
  cases edge with
  | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  | step_call =>
    have away : ¬ Active (.Kcall dst f e le k) (.State f .Sskip k e mid after) :=
      fun h => Nat.not_succ_le_self _ (Active.le h)
    obtain ⟨pref,v,next,tail,eq,run,live,rest,cut⟩ := first_pop (by exact Or.inl rfl) path away
    refine ⟨(E0,_) :: pref,v,next,tail,congrArg _ eq,⟨firstEdge,run⟩,
      ?_,rest,?_⟩
    · intro x hx
      rcases List.mem_cons.mp hx with rfl | h
      · exact Or.inl rfl
      · exact live _ h
    · rw [List.cons_append,followingCall,cut]
      constructor
      · intro equal
        have := congrArg List.length equal
        simp at this
        exact this
      · intro equal; rw [equal]; rfl

/-- Each direct-call head in the shared argument induction has a uniquely
detectable first resumption. The stored partition is exactly that cut iff
the operand's proof stops there. Keep the original post and charges. -/
theorem of_segments {I : Type u} {scope ts : List Type} {params : CVarScope ts}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {size : I → Nat}
    {d : Clight.ScalarDecl} {head : Argument ctx extras size d}
    {rest : Arguments ctx extras size params} {i : I} {m : mem} {code : statement}
    {a : expr} {args : List expr} (call : head.code = .Scall dst a args)
    (parts : (Arguments.cons head rest).Segments i xi g f k e le m code xs last) :
    ∃ mid next first later x,
      let start := state.State f head.code (.Kseq (rest.wrap code) k) e le m
      let stop := state.State f .Sskip (.Kseq (rest.wrap code) k) e mid next
      let back := state.State f (rest.wrap code) k e mid next
      xs = (E0,start) :: (first ++ (E0,back) :: later) ∧
      Actual xi g start first stop ∧
      head.post i le m (events first) mid next x ∧
      (required extras).Holds (withExtras head.base head.extra) (size i) start first stop ∧
      Actual xi g back later last ∧ rest.Segments i xi g f k e mid next code later last ∧
      (followingCall xs = later ↔ ∀ y ∈ first.dropLast, depth k < level y.2) := by
  obtain ⟨_,mid,next,first,later,x,eq,path,post,cost,more,parts⟩ := parts
  refine ⟨mid,next,first,later,x,eq,path,post,cost,more,parts,?_⟩
  rw [eq,call]
  rw [call] at path
  obtain ⟨ys,v,after,tail,rfl,_,live,_,cut⟩ :=
    call_boundary path later (E0,.State f (.Scall dst a args) (.Kseq (rest.wrap code) k) e le m)
      (E0,.State f (rest.wrap code) k e mid next)
  rw [cut]
  cases tail with
  | nil =>
    rw [List.dropLast_concat]
    exact ⟨fun _ y hy => Active.le (live y hy),fun _ => rfl⟩
  | cons y tail =>
    constructor
    · intro h; cases h
    intro all
    rw [List.dropLast_append_of_ne_nil (by simp),List.dropLast_cons_of_ne_nil (by simp)] at all
    exact False.elim (Nat.lt_irrefl _ (all _ (List.mem_append_right _ (.head _))))

private theorem premature {v frame m} (pref extra : History)
    (found : ∃ tr, (tr,state.Returnstate v frame m) ∈ pref) (len : 4 ≤ extra.length) :
    1 < (following (pref ++ extra)).length := by
  obtain ⟨tr,mem⟩ := found
  induction pref with
  | nil => contradiction
  | cons pair xs ih =>
    obtain ⟨u,t⟩ := pair
    cases t with
    | Returnstate => simp [following]; omega
    | State | Callstate =>
      apply ih
      exact (List.mem_cons.mp mem).resolve_left (by simp)

private def ret := statement.Sreturn (some (.Etempvar (tempId 0) (intType .s32)))
private def invoke (i : Nat) :=
  callCode (some (tempId 0)) (Static.poolId 0 i) [] (intType .s32) []
private def caller (i : Nat) := Main.functionOf [(tempId 0,intType .s32)]
    (.Ssequence (invoke i) ret)

/-- Invert the recorded entry and dispatch, without re-running either
function or assuming the value returned. -/
private theorem enter {i : Nat} {fn : function} {m : mem}
    (link : Resolves g empty_env (Static.poolId 0 i) (.Internal fn) [] (intType .s32))
    (path : Actual xi g (.Callstate (.Internal (caller i)) [] k m) xs last)
    (done : ∃ v c after, last = .Returnstate v c after) :
    ∃ first second ys,
      let frame := cont.Kcall (some (tempId 0)) (caller i) empty_env
        (create_undef_temps [(tempId 0,intType .s32)]) (.Kseq ret k)
      xs = (E0,first) :: (E0,second) :: (E0,state.Callstate (.Internal fn) [] frame m) :: ys ∧
      Actual xi g (.Callstate (.Internal fn) [] frame m) ys last := by
  obtain ⟨v,c,after,rfl⟩ := done
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
  · cases (show state.Callstate .. = state.Returnstate .. from path)
  obtain ⟨edge,path⟩ := path
  obtain ⟨rfl,rfl⟩ := (Main.enter _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · cases (show state.State .. = state.Returnstate .. from path)
  obtain ⟨edge,path⟩ := path
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,us⟩ := zs
  · cases (show state.State .. = state.Returnstate .. from path)
  obtain ⟨edge,path⟩ := path
  obtain ⟨rfl,rfl⟩ := (resolved_entry link ExactArgs.nil xi _ _ _ _ _).mp edge
  exact ⟨_,_,_,rfl,path⟩

open Examples.BodyAdmission.Registry.Stored
open Examples.BodyAdmission

/-- The actual linked chain 4 → 3 → 0. After slot 3 returns to slot 4's
sequence, only the final return remains. The earlier cut stops inside 3. -/
theorem nested (xi : ExternalCalls) :
    let code := fiveReady.linked
    ∃ s xs last, initial_state code s ∧ Actual xi (globalenv code) s xs last ∧
      final_state last (word 0) ∧
      (followingCall xs.tail).length = 1 ∧ 1 < (following xs.tail).length := by
  intro code
  obtain ⟨m,start⟩ := fiveReady.initialized outer rfl rfl
  obtain ⟨xs,last,_,path,post⟩ :=
    (fiveReady.execution outer rfl rfl safeBody.context () xi start).2.record.execution
  have final : final_state last (word 0) := post.1
  refine ⟨_,_,_,start,path,final,?_⟩
  cases final
  obtain ⟨one,two,ys,rfl,run⟩ :=
    enter (i := 3) (fn := caller 0) (fiveReady.resolves middle (slot := 3) rfl)
      path ⟨_,_,_,rfl⟩
  obtain ⟨pre,v,next,tail,rfl,body,live,rest,cut⟩ :=
    first_pop (by exact Or.inl rfl) run (by intro h; exact h)
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := tail
  · cases (show state.State .. = state.Returnstate .. from rest)
  obtain ⟨edge,rest⟩ := rest
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,us⟩ := zs
  · cases (show state.State .. = state.Returnstate .. from rest)
  obtain ⟨edge,rest⟩ := rest
  unfold ret at edge
  cases edge
  cases us with
  | cons x us => obtain ⟨_,_⟩ := x; cases rest.1
  | nil =>
    constructor
    · simpa only [List.tail_cons,followingCall,List.append_nil,List.length_drop,
        List.length_cons,List.length_nil,Nat.reduceSub] using
        congrArg (fun ys : History => (ys.drop 1).length) (cut [])
    obtain ⟨x,y,inside,rfl,child⟩ :=
      enter (i := 0) (fn := safeBody.closedFunction)
        (fiveReady.resolves (.base (body := safeBody)) (slot := 0) rfl) body ⟨_,_,_,rfl⟩
    obtain ⟨sub,w,mem,rem,rfl,subpath,_,_,_⟩ :=
      first_pop (by exact Or.inl rfl) child
        (by intro h; have := h.le; change 2 ≤ 1 at this; omega)
    rcases subpath.endpoint with bad | found
    · cases bad
    simp only [List.tail_cons,List.cons_append,List.append_assoc]
    obtain ⟨tr,member⟩ := found
    refine premature (_ :: _ :: _ :: _ :: _ :: sub) _
      ⟨tr,.tail _ (.tail _ (.tail _ (.tail _ (.tail _ member))))⟩ ?_
    simp

end TestNestedArgumentHistory
