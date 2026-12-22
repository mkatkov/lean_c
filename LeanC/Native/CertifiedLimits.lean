import LeanC.ExprUsage
import LeanC.Native.CertifiedBranch

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {R : Type} [CResourceType R] [CResource R] {Rs : List Type}

/-- A resource can support a decidable sufficient check for a requested
limit. The comparison must preserve its interpretation on every history.
Certification itself never requires decidable comparison. -/
class Law.Check (law : Law R) where
  fits : R → R → Nat → Bool
  sound : ∀ {derived limit size s xs t}, fits derived limit size = true →
    law.holds derived size s xs t → law.holds limit size s xs t

instance : Law.Check transitions where
  fits a b n := decide (a.val n ≤ b.val n)
  sound ok h := Nat.le_trans h (of_decide_eq_true ok)

instance : Law.Check storage where
  fits a b n := decide (a.peak.val n ≤ b.peak.val n ∧ a.retained.val n ≤ b.retained.val n)
  sound ok h := by
    obtain ⟨peak,kept⟩ := of_decide_eq_true ok
    exact h.relax (Nat.le_refl _) peak kept

instance : Law.Check temporaryBytes where
  fits a b n := decide (a.val n ≤ b.val n)
  sound ok h := h.relax (Nat.le_refl _) (of_decide_eq_true ok) (Nat.le_refl _)

/-- Compare every slot under its own law. A missing checker cannot
silently remove an obligation. -/
class Rules.Check (rules : Rules Rs) where
  fits : RStore Rs → RStore Rs → Nat → Bool
  sound : ∀ {derived limit size s xs t}, fits derived limit size = true →
    rules.Holds derived size s xs t → rules.Holds limit size s xs t

instance : Rules.Check .nil where
  fits _ _ _ := true
  sound := by intro _ limit _ _ _ _ _ _; cases limit; trivial

instance {law : Law R} {rules : Rules Rs} [head : Law.Check law] [rest : Rules.Check rules] :
    Rules.Check (.cons law rules) where
  fits a b n := head.fits (a.get .head) (b.get .head) n && rest.fits (tail a) (tail b) n
  sound := by
    intro a b n s xs t ok h
    cases a
    cases b
    obtain ⟨one,more⟩ := Bool.and_eq_true_iff.mp ok
    exact ⟨head.sound one h.1,rest.sound more h.2⟩

instance {rules : Rules Rs} [Rules.Check rules] : Rules.Check (required rules) := by
  unfold required
  infer_instance

namespace Certified
variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {extras : Rules ctx.rs} {size : I → Nat}
    {α : Type} [IsCType α] {source : CExpr (ScopedDraft scope) α}
    {correct : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {write : Option (StoreRhs scope)}

/-- The source paths depend only on the original expression and the
optional assignment operand. They can be checked before code generation. -/
def usage (_cert : Certified ctx extras source correct size pre post write) (n : Nat) : CExpr.Usage :=
  source.operationUsage write n

variable (c : Certified ctx extras source correct size pre post write)

theorem source_bounds (n : Nat) :
    (c.usage n).Fits (c.time.val n) (c.cells.val n) :=
  c.resources.bounds n

theorem complexity {T M : Type} [HasQuantRep .time T] [HasQuantRep .memory M]
    (ht : CostSpec StepCost .time T c.time) (hm : CostSpec CellCost .memory M c.cells) :
    ∃ kt km : Nat, ∀ n, (c.usage n).Fits
      (kt * max (HasQuantRep.rep (axis := .time) (α := T) n) 1)
      (km * max (HasQuantRep.rep (axis := .memory) (α := M) n) 1) :=
  CExpr.Usage.complexity c.source_bounds ht hm

def fitsSourceAt (n : Nat) (work : StepCost) (cells : CellCost) : Bool :=
  decide (c.time.val n ≤ work.val n ∧ c.cells.val n ≤ cells.val n)

theorem fitsSourceAt_sound {n : Nat} {work : StepCost} {cells : CellCost}
    (fits : c.fitsSourceAt n work cells = true) :
    (c.usage n).Fits (work.val n) (cells.val n) :=
  (c.source_bounds n).relax (of_decide_eq_true fits).1 (of_decide_eq_true fits).2

/-- This evidence describes exactly what an existing certificate lets
an extension use, including all previously certified resources. -/
def evidence : Evidence := fun n s xs last =>
  ∃ i fn k e le m le' m', n = size i ∧ s = .State fn c.code k e le m ∧
    last = .State fn .Sskip k e le' m' ∧ post i le m (events xs) le' m' ∧
    Budget s xs last (c.steps.val n) (c.space.peak.val n) (c.space.retained.val n) ∧
    extras.Holds ctx.store n s xs last

/-- Register another resource on a completed certificate. Preserve
the input contract, source proof, code, base costs and earlier laws. -/
def withResource (law : Law R) (value : R) [support : HistoryLaw c.evidence law value] :
    Certified (CContext.setResource ctx value) (.cons law extras) source correct size pre post write := by
  refine ⟨c.resources.transfer rfl,c.code,c.bounds,c.original,?_⟩
  intro i xi g fn k e le m init
  apply Total.weaken (Total.record (c.execute i xi g fn k e le m init))
  rintro xs last ⟨run,out,steps,space,more⟩
  obtain ⟨le',m',eq,result⟩ := out
  have proof := support.sound (size i) run
    ⟨i,fn,k,e,le,m,le',m',rfl,rfl,eq,result,⟨steps,space.space,space.exit⟩,more⟩
  exact ⟨⟨le',m',eq,result⟩,steps,space,proof,more⟩

theorem withResource_preserves (law : Law R) (value : R) [HistoryLaw c.evidence law value] :
    (c.withResource law value).code = c.code ∧ (c.withResource law value).bounds = c.bounds ∧
    ∀ i xi g fn k e le m, pre i xi g e le m →
      let start := state.State fn c.code k e le m
      Total xi g start fun xs last =>
        (∃ le' m', last = .State fn .Sskip k e le' m' ∧ post i le m (events xs) le' m') ∧
        Budget start xs last (c.steps.val (size i)) (c.space.peak.val (size i))
          (c.space.retained.val (size i)) ∧
        law.holds value (size i) start xs last ∧ extras.Holds ctx.store (size i) start xs last :=
  ⟨rfl,rfl,(c.withResource law value).guarantees⟩

def fitsAt [Rules.Check extras] (n : Nat) (stepLimit : StepCost) (space : Storage) (limits : RStore ctx.rs) : Bool :=
  Rules.Check.fits (rules := required extras) (withExtras c.bounds ctx.store)
    (withExtras (costs stepLimit space.peak space.retained) limits) n

theorem fitsAt_sound [Rules.Check extras] {stepLimit : StepCost} {space : Storage} {limits : RStore ctx.rs}
    (i : I) (ok : c.fitsAt (size i) stepLimit space limits = true)
    (xi : ExternalCalls) (g : genv) (fn : function) (k : cont) (e : env) (le : temp_env) (m : mem)
    (init : pre i xi g e le m) :
    let start := state.State fn c.code k e le m
    Total xi g start fun xs last =>
      (∃ le' m', last = .State fn .Sskip k e le' m' ∧ post i le m (events xs) le' m') ∧
      Budget start xs last (stepLimit.val (size i)) (space.peak.val (size i)) (space.retained.val (size i)) ∧
      extras.Holds limits (size i) start xs last := by
  apply Total.weaken (c.execute i xi g fn k e le m init)
  intro xs last h
  obtain ⟨steps,bytes,additional⟩ := Rules.Check.sound (rules := required extras) ok h.2
  exact ⟨h.1,⟨steps,bytes.space,bytes.exit⟩,additional⟩

/-- The exact code of this certificate on a realizable domain. The origin
claim is only as strong as `correct` in the indexed certificate. For public
delivery the source family must select the certificate itself. -/
structure Delivered (domain : Entry I) (stepLimit : StepCost) (space : Storage)
    (limits : RStore ctx.rs) (work : StepCost) (cells : CellCost) (code : statement) : Prop where
  exactCode : code = c.code
  original : correct source code
  resources : CExpr.ResourceProof ctx source write
  inputs : Nonempty I
  initialized : ∀ i, ∃ xi g e le m, domain i xi g e le m
  matchesEntry : ∀ i xi g e le m, domain i xi g e le m → pre i xi g e le m
  sourceFits : ∀ i, (c.usage (size i)).Fits (work.val (size i)) (cells.val (size i))
  execute : ∀ i xi g fn k e le m, domain i xi g e le m →
    let start := state.State fn code k e le m
    Total xi g start fun xs last =>
      (∃ le' m', last = .State fn .Sskip k e le' m' ∧ post i le m (events xs) le' m') ∧
      Budget start xs last (stepLimit.val (size i)) (space.peak.val (size i))
        (space.retained.val (size i)) ∧
      extras.Holds limits (size i) start xs last

/-- Delivery with a proof of the caller's limits. The implication
covers every slot for the same execution, even for resource laws
with no decidable comparison. -/
def deliverBy [Nonempty I] (domain : Entry I) (stepLimit : StepCost) (space : Storage) (limits : RStore ctx.rs)
    (inhabited : ∀ i, ∃ xi g e le m, domain i xi g e le m)
    (covers : ∀ i xi g e le m, domain i xi g e le m → pre i xi g e le m)
    (transfer : ∀ i s xs t,
      (required extras).Holds (withExtras c.bounds ctx.store) (size i) s xs t →
      (required extras).Holds (withExtras (costs stepLimit space.peak space.retained) limits)
        (size i) s xs t)
    (work : StepCost := c.time) (cells : CellCost := c.cells)
    (sourceFits : ∀ i, (c.usage (size i)).Fits (work.val (size i)) (cells.val (size i)) :=
      by intro i; exact LeanC.Native.Resource.Certified.source_bounds _ _) :
    {code : statement // c.Delivered domain stepLimit space limits work cells code} :=
  ⟨c.code,rfl,c.original,c.resources,inferInstance,inhabited,covers,sourceFits,by
    intro i xi g fn k e le m init
    apply Total.weaken (c.execute i xi g fn k e le m (covers i xi g e le m init))
    intro xs last h
    obtain ⟨steps,bytes,additional⟩ := transfer i _ _ _ h.2
    exact ⟨h.1,⟨steps,bytes.space,bytes.exit⟩,additional⟩⟩

/-- Deliver the code with all derived bounds and no comparison. -/
def deliver [Nonempty I] (domain : Entry I)
    (inhabited : ∀ i, ∃ xi g e le m, domain i xi g e le m)
    (covers : ∀ i xi g e le m, domain i xi g e le m → pre i xi g e le m) :=
  c.deliverBy domain c.steps c.space ctx.store inhabited covers (fun _ _ _ _ h => h)

/-- Check all limits for every input size and apply the same proof rule. -/
def deliverWithin [Nonempty I] [Rules.Check extras] (domain : Entry I)
    (stepLimit : StepCost) (space : Storage) (limits : RStore ctx.rs)
    (inhabited : ∀ i, ∃ xi g e le m, domain i xi g e le m)
    (covers : ∀ i xi g e le m, domain i xi g e le m → pre i xi g e le m)
    (fits : ∀ i, c.fitsAt (size i) stepLimit space limits = true)
    (work : StepCost := c.time) (cells : CellCost := c.cells)
    (fitsSource : ∀ i, c.fitsSourceAt (size i) work cells = true :=
      by intro i; unfold LeanC.Native.Resource.Certified.fitsSourceAt; exact decide_eq_true ⟨Nat.le_refl _,Nat.le_refl _⟩) :=
  c.deliverBy domain stepLimit space limits inhabited covers
    (fun i _ _ _ h => Rules.Check.sound (rules := required extras) (fits i) h)
    work cells (fun i => c.fitsSourceAt_sound (fitsSource i))

end Certified
end LeanC.Native.Resource
