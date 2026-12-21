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

/-- A split of the concrete history at the sequence boundaries used by
argument evaluation. Each operand retains its entry state, converted
result, actual path and its own complete resource proof. The suffix
includes the consumer and begins in the operand's resulting state. -/
def Segments {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params)
    (i : I) (xi : ExternalCalls) (g : genv) (f : function) (k : cont) (e : env)
    (le : temp_env) (m : mem) (code : statement) (xs : History) (last : state) : Prop :=
  match as with
  | .nil => True
  | .cons a tail =>
    let rest := tail.wrap code
    let start := state.State f a.code (.Kseq rest k) e le m
    a.pre i xi g e le m ∧
    ∃ mid next first later x,
      let stop := state.State f .Sskip (.Kseq rest k) e mid next
      let resume := state.State f rest k e mid next
      xs = (E0,start) :: (first ++ (E0,resume) :: later) ∧
      Actual xi g start first stop ∧
      a.post i le m (events first) mid next x ∧
      (required extras).Holds (withExtras a.base a.extra) (size i) start first stop ∧
      Actual xi g resume later last ∧
      tail.Segments i xi g f k e mid next code later last

/-- A client can strengthen the argument postconditions on the same
execution that supplies the converted values. Each head explains how
its observation combines with the observation of the suffix. -/
def Observes {ts : List Type} {params : CVarScope ts} (as : Arguments ctx extras size params)
    (i : I) (xi : ExternalCalls) (g : genv) (f : function) (k : cont) (e : env)
    (code : statement) (observe : History → Prop) : Prop :=
  match as with
  | .nil => ∀ xs, observe xs
  | .cons a tail =>
    let rest := tail.wrap code
    ∃ suffix : History → Prop, tail.Observes i xi g f k e code suffix ∧
      ∀ le m, a.pre i xi g e le m →
        ExecutesRecorded (required extras) (withExtras a.base a.extra) (size i)
          xi g f (.Kseq rest k) e le m a.code fun first mid next =>
            (∃ x, a.post i le m (events first) mid next x) ∧
            ∀ later, suffix later → observe ((E0,.State f a.code (.Kseq rest k) e le m) ::
              (first ++ (E0,.State f rest k e mid next) :: later))

/-- Keep the exact history partition while passing the ordered values
and trace to the consumer. All budget proofs use this same partition. -/
theorem executeObserved {as : Arguments ctx extras size params} {i xi g f k e le m}
    {base : RStore [StepCost, Storage]} {more : RStore ctx.rs} {code : statement} {Q : Post}
    {observe : History → Prop} (observed : as.Observes i xi g f k e code observe)
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (ready : as.Ready i xi g e le m)
    (finish : ∀ tr last after vs, as.Eval i le m tr last after vs →
      Executes (required extras) (withExtras base more) (size i) xi g f k e last after code
        (fun rest => Q (Eapp tr rest))) :
    (required extras).Guarantees (withExtras (as.bounds base) (as.extra more))
      (size i) xi g (.State f (as.wrap code) k e le m) fun xs last =>
        (∃ out after, last = .State f .Sskip k e out after ∧ Q (events xs) out after) ∧
        as.Segments i xi g f k e le m code xs last ∧ observe xs := by
  induction as generalizing le m Q observe with
  | nil =>
    apply Total.weaken (finish E0 le m [] ⟨rfl,rfl,rfl,rfl⟩)
    exact fun _ _ done => ⟨⟨done.1,trivial,observed _⟩,done.2⟩
  | @cons ts ps d a tail ih =>
    obtain ⟨entry,permitted⟩ := ready
    obtain ⟨suffix,tailObs,run⟩ := observed
    rw [bounds, extra, sequence_split, wrap]
    let rest := tail.wrap code
    let start := state.State f (.Ssequence a.code rest) k e le m
    let head := state.State f a.code (.Kseq rest k) e le m
    have enter := Main.begin_sequence xi g f a.code rest k e le m
    refine .step ⟨_,_,(enter _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr t edge
    obtain ⟨rfl,rfl⟩ := (enter _ _).mp edge
    apply Total.thenDo (Total.record (run le m entry))
    rintro first _ ⟨path,⟨mid,next,rfl,⟨x,out⟩,combine⟩,cost⟩
    obtain ⟨init,kept⟩ := permitted (events first) mid next x out
    have resume := Main.resume_sequence xi g f rest k e mid next
    refine .step ⟨_,_,(resume _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr t step
    obtain ⟨rfl,rfl⟩ := (resume _ _).mp step
    have remaining := ih (Q := fun tr => Q (Eapp (events first) tr)) tailObs init (by
      intro tr last after vs run
      have call := finish (Eapp (events first) tr) last after (scalarDatum d.kind x :: vs)
        ⟨events first,mid,next,x,tr,vs,out,run,kept _ _ _ _ run,rfl,rfl⟩
      simp only [CompCert4Lean.Common.Events.Eapp_assoc (events first) tr] at call
      exact call)
    apply Total.weaken (Total.record remaining)
    rintro later last ⟨suffix,⟨⟨final,after,done,result⟩,segments,seen⟩,charge⟩
    refine ⟨⟨⟨final,after,done,?_⟩,
      ⟨entry,mid,next,first,later,x,rfl,path,out,cost,suffix,segments⟩,combine _ seen⟩,
      Rules.seq_sound (tick start head rfl) (Rules.seq_sound cost
        (Rules.seq_sound (tick (.State f .Sskip (.Kseq rest k) e mid next)
          (.State f rest k e mid next) rfl) charge))⟩
    rw [events,events_append]
    exact result

/-- Keep the exact history partition while passing the ordered values
and trace to the consumer. All budget proofs use this same partition. -/
theorem executeRecorded {as : Arguments ctx extras size params} {i xi g f k e le m}
    {base : RStore [StepCost, Storage]} {more : RStore ctx.rs} {code : statement} {Q : Post}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (ready : as.Ready i xi g e le m)
    (finish : ∀ tr last after vs, as.Eval i le m tr last after vs →
      Executes (required extras) (withExtras base more) (size i) xi g f k e last after code
        (fun rest => Q (Eapp tr rest))) :
    (required extras).Guarantees (withExtras (as.bounds base) (as.extra more))
      (size i) xi g (.State f (as.wrap code) k e le m) fun xs last =>
        (∃ out after, last = .State f .Sskip k e out after ∧ Q (events xs) out after) ∧
        as.Segments i xi g f k e le m code xs last := by
  have observed : as.Observes i xi g f k e code (fun _ => True) := by
    clear ready finish
    induction as with
    | nil => exact fun _ => trivial
    | cons a tail ih =>
      refine ⟨_,ih,?_⟩
      intro le m pre
      apply Total.weaken (a.execute i xi g f (.Kseq (tail.wrap code) k) e le m pre)
      rintro _ _ ⟨⟨mid,next,rfl,out⟩,cost⟩
      exact ⟨⟨mid,next,rfl,out,fun _ _ => trivial⟩,cost⟩
  apply Total.weaken (executeObserved observed tick ready finish)
  exact fun _ _ run => ⟨⟨run.1.1,run.1.2.1⟩,run.2⟩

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
  apply Total.weaken (executeRecorded tick ready finish)
  exact fun _ _ run => ⟨run.1.1,run.2⟩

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
