import Tests.TestLibcRecovery

/-!
Execution of the loop observed after SimplExpr. The source visit proof
determines which branches execute. A probe may store into the frame
but must preserve the parameters and cursor. No C text is generated here.
-/
namespace Tests.LibcWalk
open LeanC LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Clight.IntegerModel LeanC.BoundedScan
open Tests.LibcRecovery Tests.LibcLocals
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open Copy (Runs)

def word (id : ident) (j : Nat) (ok : InRange .u64 j) : Binding :=
  .mk id (.integer (.fixed .u64)) j ok

structure Live (ge : genv) (fn : function) (ps : List Binding) (initial : mem) (e : env)
    (m : mem) : Prop where
  active : Active ge (formals ps ++ fn.fn_vars) initial e m
  held : ∀ a ∈ ps, Resident e m a

variable {ge : genv} {fn : function} {ps : List Binding} {initial m : mem} {e : env}
    {xi : ExternalCalls} {le : temp_env} {k : cont} {i len : ident} {n j price : Nat}
    {α : Type} {p : Fin n → Option α} {r : Option (Fin n × α)} {tr : List Nat}
    {inspect : statement} {hit miss : expr} {value : Fin n → α → val}

/-- Executing the assignment together with its leading skip preserves
all parameters by declaration disjointness. -/
theorem Live.store (h : Live ge fn ps initial e m) (a : Binding)
    (slot : (a.id,a.type) ∈ fn.fn_vars) {rhs : expr}
    (arg : ExactValue ge e le m rhs a.datum) (ty : typeof rhs = a.type) :
    ∃ after, Live ge fn ps initial e after ∧ Resident e after a ∧
      (∀ b, b.id ≠ a.id → Resident e m b → Resident e after b) ∧
      ∀ xi k d t, Runs xi ge d (.State fn .Sskip k e le after) t →
        Runs xi ge (d+3) (.State fn (wrapped (.Sassign (localPlace a.id a.type) rhs)) k e le m) t := by
  obtain ⟨after,live,space,held,other,store⟩ := h.active.assign a
    (List.mem_append_right _ slot) arg (by rw [ty]; exact a.self_cast m)
  refine ⟨after,⟨live,?_⟩,held,other,?_⟩
  · intro b member
    apply other b _ (h.held b member)
    have unique := h.active.unique
    rw [List.map_append,names] at unique
    intro eq
    exact (List.nodup_append.mp unique).2.2 a.id (List.mem_map.mpr ⟨b,member,eq⟩)
      a.id (List.mem_map.mpr ⟨_,slot,rfl⟩) rfl
  · intro xi k d t rest
    apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
    exact Runs.next (store _ _ _) space rest

def Probe (ge : genv) (fn : function) (ps : List Binding) (initial : mem) (i : ident)
    (inspect : statement) (hit : expr) (price : Nat) (p : Fin n → Option α)
    (value : Fin n → α → val) (tr : List Nat) :=
  ∀ e le m, Live ge fn ps initial e m → ∀ j : Fin n, j.val ∈ tr →
    ∀ hj, Resident e m (word i j.val hj) →
    ∃ mid, Live ge fn ps initial e mid ∧
      Resident e mid (word i j.val hj) ∧
      (∀ a, p j = some a → ExactValue ge e le mid hit (value j a)) ∧
      ∀ xi k d t, Runs xi ge d
        (.State fn (if (p j).isSome then exitAt hit else .Sskip) k e le mid) t →
        Runs xi ge (d+price) (.State fn inspect k e le m) t

private def inner (i len : ident) (miss : expr) (inspect : statement) :=
  iteration i len miss inspect (advance i)

private def branch (i len : ident) (miss : expr) (inspect : statement) (k : cont) :=
  cont.Kseq (advance i) (.Kloop1 (inner i len miss inspect) .Sskip k)

private theorem guarded {d : Nat} {t : state} {x : Int}
    (flag : ExactValue ge e le m (test i len) (intValue .s32 x)) (ok : InRange .s32 x)
    (rest : Runs xi ge d (.State fn (if x ≠ 0 then inspect else exitAt miss)
      (branch i len miss inspect k) e le m) t) :
    Runs xi ge (d+9) (.State fn (.Sloop (inner i len miss inspect) .Sskip) k e le m) t := by
  apply Runs.next (Copy.enter _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
  exact Runs.next (flag.step_if rfl ok _ _ _ _ _) (Extra.same m) rest

private theorem exiting (x : expr) :
    Runs xi ge 2 (.State fn (exitAt x) k e le m) (.State fn (.Sreturn (some x)) k e le m) := by
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  exact Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m) .done

private def remaining (price j : Nat) (r : Option (Fin n × α)) :=
  (15+price) * (Scan.cursor r - j) + (if r.isSome then 2+price else 2) + 9

private theorem walk (v : Visits p j r tr) (fits : InRange .u64 n)
    (extent : word len n fits ∈ ps) (slot : (i,intType .u64) ∈ fn.fn_vars)
    (probe : Probe ge fn ps initial i inspect hit price p value tr)
    (live : Live ge fn ps initial e m)
    {hj : InRange .u64 j} (idx : Resident e m (word i j hj))
    (xi : ExternalCalls) (k : cont) (miss : expr) :
    ∃ out, Live ge fn ps initial e out ∧
      (∀ a b, r = some (a,b) → ExactValue ge e le out hit (value a b)) ∧
      Runs xi ge (remaining price j r)
        (.State fn (.Sloop (inner i len miss inspect) .Sskip) k e le m)
        (.State fn (.Sreturn (some (if r.isSome then hit else miss)))
          (branch i len miss inspect k) e le out) := by
  induction v generalizing m with
  | exhausted =>
    have flag := Scan.guard_value fits (Nat.le_refl n) rfl (idx.read ge le) rfl ((live.held _ extent).read ge le)
    rw [ite_eq_right (Nat.lt_irrefl n)] at flag
    refine ⟨m,live,by simp,?_⟩
    rw [remaining,Scan.cursor,Nat.sub_self,Nat.mul_zero,Nat.zero_add]
    apply guarded flag (by decide)
    exact exiting miss
  | hit a b yes =>
    have flag := Scan.guard_value fits (Nat.le_of_lt a.isLt) rfl (idx.read ge le) rfl ((live.held _ extent).read ge le)
    rw [ite_eq_left a.isLt] at flag
    obtain ⟨mid,ok,_,record,step⟩ := probe e le m live a (by simp) hj idx
    rw [yes] at step
    refine ⟨mid,ok,?_,?_⟩
    · rintro _ _ eq; cases eq; exact record b yes
    · rw [remaining,Scan.cursor,Nat.sub_self,Nat.mul_zero,Nat.zero_add]
      apply guarded flag (by decide)
      exact step _ _ 2 _ (exiting hit)
  | @advance a no out tail v ih =>
    have flag := Scan.guard_value fits (Nat.le_of_lt a.isLt) rfl (idx.read ge le) rfl ((live.held _ extent).read ge le)
    rw [ite_eq_left a.isLt] at flag
    obtain ⟨mid,ok,cur,_,step⟩ := probe e le m live a (by simp) hj idx
    rw [no] at step
    obtain ⟨next,valid,held,_,store⟩ := ok.store (word i (a.val+1) (Scan.fits_le fits a.isLt))
      slot (Scan.next_value fits a.isLt rfl (cur.read ge le)) rfl
    obtain ⟨last,done,result,rest⟩ := ih
      (fun env l mem h b hb => probe env l mem h b (List.mem_cons_of_mem _ hb))
      valid held
    refine ⟨last,done,result,?_⟩
    have lo := Scan.cursor_le v
    rw [show remaining price a.val out = remaining price (a.val+1) out + 6 + price + 9 by
      unfold remaining
      rw [show Scan.cursor out - a.val = Scan.cursor out - (a.val+1) + 1 by omega, Nat.mul_succ]
      omega]
    apply guarded flag (by decide)
    apply step
    apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same mid)
    apply store
    apply Runs.next (Copy.advance_step _ _ _ _ _ _ _ _ _) (Extra.same next)
    exact Runs.next (Copy.repeat_step _ _ _ _ _ _ _ _ _) (Extra.same next) rest


/-- Each failed probe also executes the increment and loop back edge.
The hit path pays for one last probe without either of those steps. -/
def steps (price : Nat) (r : Option (Fin n × α)) :=
  18 + (15+price) * Scan.cursor r + (if r.isSome then price else 0)

theorem steps_le (price : Nat) (r : Option (Fin n × α)) :
    steps price r ≤ 18 + (15+price)*n := by
  cases r with
  | none => exact Nat.le_refl _
  | some a =>
    have h := Nat.mul_le_mul_left (15+price) a.1.isLt
    rw [Nat.mul_succ] at h
    simp only [steps,Scan.cursor,Option.isSome_some,ite_true]
    omega

theorem execute (v : Visits p 0 r tr) (fits : InRange .u64 n)
    (body : fn.fn_body = firstTest i len miss inspect (advance i))
    (params : fn.fn_params = formals ps)
    (unique : ((formals ps ++ fn.fn_vars).map Prod.fst).Nodup)
    (extent : word len n fits ∈ ps) (slot : (i,intType .u64) ∈ fn.fn_vars)
    (probe : Probe ge fn ps initial i inspect hit price p value tr)
    (answer : val)
    (success : ∀ a b, r = some (a,b) → value a b = answer)
    (failure : r = none → ∀ e le m, ExactValue ge e le m miss answer)
    (cast : ∀ m, Cop.sem_cast answer (typeof (if r.isSome then hit else miss))
      fn.fn_return m = some answer) :
    Execution ge fn (actuals ps) answer initial (steps price r)
      (frameBytes ge (fn.fn_params ++ fn.fn_vars)) := by
  intro xi k resume
  obtain ⟨e,m,active,held,entry⟩ := LibcLocals.enter ge initial fn ps params unique
  let le := create_undef_temps fn.fn_temps
  have live : Live ge fn ps initial e m := ⟨active,held⟩
  obtain ⟨first,valid,idx,_,store⟩ := live.store (word i 0 (by decide)) slot
    (integerLiteral_exact (le := le) .u64 0) rfl
  obtain ⟨out,final,record,rest⟩ := walk v fits extent slot probe valid idx xi k miss (le := le)
  let ret := if r.isSome then hit else miss
  have read : ExactValue ge e le out ret answer := by
    unfold ret
    cases eq : r with
    | none => exact failure eq _ _ _
    | some a => exact success _ _ eq ▸ record _ _ eq
  have run : Runs xi ge (remaining price 0 r + 5)
      (.State fn fn.fn_body k e le m)
      (.State fn (.Sreturn (some ret)) (branch i len miss inspect k) e le out) := by
    rw [body]
    apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply store
    exact Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same first) rest
  obtain ⟨after,free,freed,same⟩ := final.active.release
  have total := returnAfterUpdates (entry xi k) active.peak free freed same run
    resume read (cast _)
  have time : steps price r = remaining price 0 r + 5 + 2 := by
    unfold steps remaining
    rw [Nat.sub_zero]
    split <;> omega
  rw [time,params]
  exact total.weaken fun _ _ h => ⟨after,h⟩

end Tests.LibcWalk
