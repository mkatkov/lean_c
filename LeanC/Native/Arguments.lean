import LeanC.Native.Argument

namespace LeanC.Native.Resource
open LeanC.Native.Aggregate LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope ts : List Type} {params : CVarScope ts} {I : Type u}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {size : I → Nat}

/-- Each cons extends the original parameter scope. The same index is
used by CFunctionType and by the source argument trees. -/
inductive Arguments (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (size : I → Nat) :
    {ts : List Type} → CVarScope ts → Type (max 1 u) where
  | nil : Arguments ctx extras size .nil
  | cons {ts : List Type} {ps : CVarScope ts} {d : ScalarDecl}
      (head : Argument ctx extras size d) (tail : Arguments ctx extras size ps) :
      Arguments ctx extras size (.cons d.type ps)

namespace Arguments

def terms {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (i : Fin ts.length) :
    @CExpr (ScopedDraft scope) _ (ts.get i) (params.witnessAt i) :=
  match as, i with
  | .cons a _, ⟨0,_⟩ => a.source
  | .cons _ tail, ⟨j+1,h⟩ => tail.terms ⟨j,Nat.lt_of_succ_lt_succ h⟩

def types {ts : List Type} {params : CVarScope ts} : Arguments ctx extras size params → List Ctypes.type
  | .nil => []
  | @cons _ _ _ _ _ _ _ d _ tail => scalarExprType d :: tail.types

def registers {ts : List Type} {params : CVarScope ts} : Arguments ctx extras size params → List expr
  | .nil => []
  | .cons a tail => .Etempvar a.slot a.register :: tail.registers

def wrap {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (body : statement) : statement :=
  match as with
  | .nil => body
  | .cons a tail => .Ssequence a.code (tail.wrap body)

def origins {ts : List Type} {params : CVarScope ts} : Arguments ctx extras size params → Prop
  | .nil => True
  | .cons a tail => a.origin a.source a.code ∧ tail.origins

theorem original (as : Arguments ctx extras size params) : as.origins := by
  induction as with
  | nil => trivial
  | cons a _ ih => exact ⟨a.original,ih⟩

theorem arity (as : Arguments ctx extras size params) :
    as.types.length = ts.length ∧ as.registers.length = ts.length := by
  induction as with
  | nil => exact ⟨rfl,rfl⟩
  | cons _ _ ih => exact ⟨congrArg Nat.succ ih.1,congrArg Nat.succ ih.2⟩

/-- Record exactly the statements evaluated, their order, and the
converted values. A saved result must survive the later evaluations. -/
def Eval {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (i : I) (le : temp_env) (m : mem)
    (tr : trace) (last : temp_env) (after : mem) (vs : List val) : Prop :=
  match as with
  | .nil => tr = E0 ∧ last = le ∧ after = m ∧ vs = []
  | @cons _ _ _ _ _ _ _ d a tail =>
    ∃ first mid mem' x rest values, a.post i le m first mid mem' x ∧
      tail.Eval i mid mem' rest last after values ∧ PTree.get a.slot last = PTree.get a.slot mid ∧
      tr = Eapp first rest ∧ vs = scalarDatum d.kind x :: values

def Ready {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (i : I) (xi : ExternalCalls)
    (g : genv) (e : env) (le : temp_env) (m : mem) : Prop :=
  match as with
  | .nil => True
  | .cons a tail => a.pre i xi g e le m ∧
    ∀ first mid mem' x, a.post i le m first mid mem' x → tail.Ready i xi g e mid mem' ∧
      ∀ rest last after values, tail.Eval i mid mem' rest last after values →
        PTree.get a.slot last = PTree.get a.slot mid

theorem Eval.exact {as : Arguments ctx extras size params} {i le m tr last after vs}
    (ev : as.Eval i le m tr last after vs) (g : genv) (e : env) :
    ExactArgs g e last after as.registers as.types vs := by
  induction as generalizing le m tr vs with
  | nil =>
    obtain ⟨_,_,_,rfl⟩ := ev
    exact .nil
  | @cons ts ps d a tail ih =>
    obtain ⟨first,mid,mem',x,rest,values,out,more,saved,_,rfl⟩ := ev
    obtain ⟨_,raw,held,cast⟩ := a.convert _ _ _ _ _ _ _ out
    exact .cons (temp_exact a.register (saved.trans held)) (cast after) (ih more)

def bounds {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (body : RStore [StepCost, Storage]) : RStore [StepCost, Storage] :=
  match as with
  | .nil => body
  | .cons a tail => sequenceCost standard oneStepCosts a.base (tail.bounds body)

def extra {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (body : RStore ctx.rs) : RStore ctx.rs :=
  match as with
  | .nil => body
  | .cons a tail => sequenceCost extras ctx.store a.extra (tail.extra body)

/-- Each argument runs once in the state produced by its predecessors.
The continuation receives the exact ordered values and trace. -/
theorem execute {as : Arguments ctx extras size params} {i xi g f k e le m}
    {base : RStore [StepCost, Storage]} {more : RStore ctx.rs} {code : statement} {Q : Post}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (ready : as.Ready i xi g e le m)
    (finish : ∀ tr last after vs, as.Eval i le m tr last after vs →
      Executes (required extras) (withExtras base more) (size i) xi g f k e last after code
        (fun rest => Q (Eapp tr rest))) :
    Executes (required extras) (withExtras (as.bounds base) (as.extra more))
      (size i) xi g f k e le m (as.wrap code) Q := by
  induction as generalizing le m Q with
  | nil => exact finish E0 le m [] ⟨rfl,rfl,rfl,rfl⟩
  | @cons ts ps d a tail ih =>
    obtain ⟨start,permitted⟩ := ready
    rw [bounds, extra, sequence_split, wrap]
    apply Executes.seq tick (a.execute i xi g f _ e le m start)
    rintro first mid mem' ⟨x,out⟩
    obtain ⟨init,kept⟩ := permitted first mid mem' x out
    apply ih init
    intro rest last after vs run
    have call := finish (Eapp first rest) last after (scalarDatum d.kind x :: vs)
      ⟨first,mid,mem',x,rest,vs,out,run,kept _ _ _ _ run,rfl,rfl⟩
    simp only [CompCert4Lean.Common.Events.Eapp_assoc first rest] at call
    exact call

/-- Sequence costs include both transitions for every Ssequence. -/
def steps {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params) (n : Nat) : Nat :=
  match as with
  | .nil => 0
  | .cons a tail => (a.base.get .head).val n + 2 + tail.steps n

theorem steps_exact (as : Arguments ctx extras size params) (body : RStore [StepCost, Storage]) (n : Nat) :
    ((as.bounds body).get .head).val n = as.steps n + (body.get .head).val n := by
  induction as with
  | nil => simp [bounds,steps]
  | cons a tail ih =>
    have step (x y : RStore [StepCost,Storage]) :
        ((sequenceCost standard oneStepCosts x y).get .head).val n =
          (x.get .head).val n + 2 + (y.get .head).val n := by
      cases x with | cons xt xs =>
      cases y with | cons yt ys =>
      change 1 + (xt.val n + (1 + yt.val n)) = xt.val n + 2 + yt.val n
      omega
    rw [bounds,steps,step,ih]
    omega

theorem storage_cons {d} (a : Argument ctx extras size d) (tail : Arguments ctx extras size params)
    (body : RStore [StepCost, Storage]) (n : Nat) :
    let usage := ((cons a tail).bounds body).get (.tail .head)
    let head := a.base.get (.tail .head)
    let rest := (tail.bounds body).get (.tail .head)
    usage.peak.val n = max (head.peak.val n) (head.retained.val n + rest.peak.val n) ∧
    usage.retained.val n = head.retained.val n + rest.retained.val n := by
  rw [bounds]
  generalize a.base = x
  generalize tail.bounds body = y
  cases x with | cons xt xs =>
  cases xs with | cons xp xtail =>
  cases y with | cons yt ys =>
  cases ys with | cons yp ytail =>
  change max 0 (0 + max (xp.peak.val n) (xp.retained.val n + max 0 (0 + yp.peak.val n))) = _ ∧
    0 + (xp.retained.val n + (0 + yp.retained.val n)) = _
  simp [RStore.get]

end Arguments

namespace Argument
variable {d : ScalarDecl} (a : Argument ctx extras size d)

/-- A single saved value has no subsequent operand that could overwrite it. -/
theorem ready_one {i xi ge e le m} (h : a.pre i xi ge e le m) :
    (Arguments.cons a .nil).Ready i xi ge e le m := by
  refine ⟨h,fun _ _ _ _ _ => ⟨trivial,?_⟩⟩
  rintro _ _ _ _ ⟨_,rfl,_,_⟩
  rfl

theorem eval_one {i le m tr mid after vs}
    (h : (Arguments.cons a .nil).Eval i le m tr mid after vs) :
    ∃ x, a.post i le m tr mid after x ∧ vs = [scalarDatum d.kind x] := by
  obtain ⟨_,_,_,x,_,_,out,⟨rfl,rfl,rfl,rfl⟩,_,rfl,rfl⟩ := h
  rw [CompCert4Lean.Common.Events.E0_right]
  exact ⟨x,out,rfl⟩

end Argument
end LeanC.Native.Resource
