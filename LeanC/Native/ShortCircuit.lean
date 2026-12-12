import LeanC.Native.EffectfulBranch

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (E0 Eapp E0_right)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {s : Nat} {xi : ExternalCalls} {ge : genv} {fn : function} {c : cont}
    {e : env} {le : temp_env} {m : mem} {dst slot : ident} {kind : IntKind}
    {P Q : Post} {cost : RStore [StepCost, Storage]} {rc : RStore ctx.rs}

namespace Logic

def assign (dst : ident) (z : Int) := statement.Sset dst (integerLiteral .s32 z)
def save (dst : ident) (z : Int) (le : temp_env) := PTree.set dst (intValue .s32 z) le
def truth (y : Int) : Int := if y ≠ 0 then 1 else 0

def normalize (code : statement) (slot dst : ident) (kind : IntKind) :=
  conditionalCode code (assign dst 1) (assign dst 0) slot kind

def normalizationCost (r : RStore [StepCost, Storage]) := conditionalBounds r oneStepCosts oneStepCosts

@[instance_reducible] def normalizationContext (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (rc : RStore ctx.rs) :=
  conditionalContext ctx extras rc ctx.store ctx.store

theorem constant (z : Int) (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) s)
    (post : Q E0 (save dst z le) m) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) s xi ge fn c e le m (assign dst z) Q :=
  Executes.set (integerLiteral_exact .s32 z) (tick _ _ rfl) post

theorem normalized [SupportsPure extras ctx.store] {code : statement}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) s)
    (run : ∀ k, Executes (required extras) (withExtras cost rc) s xi ge fn k e le m code P)
    (result : ∀ tr mid mem', P tr mid mem' → ∃ y, HoldsInt mid slot kind y)
    (post : ∀ tr mid mem' y, P tr mid mem' → HoldsInt mid slot kind y → Q tr (save dst (truth y) mid) mem') :
    Executes (required extras)
      (withExtras (normalizationCost cost) (normalizationContext ctx extras rc).store)
      s xi ge fn c e le m (normalize code slot dst kind) Q := by
  apply Executes.conditional (ctx := ctx) (yc := ctx.store) (nc := ctx.store) tick (run _) result
  · intro tr mid mem' y out held nz
    apply constant (ctx := ctx) _ tick
    have ok := post tr mid mem' y out held
    rw [truth, ite_eq_left nz] at ok
    rw [E0_right]
    exact ok
  · intro tr mid mem' y out held zero
    apply constant (ctx := ctx) _ tick
    have ok := post tr mid mem' y out held
    rw [truth, ite_eq_right (fun bad => bad zero)] at ok
    rw [E0_right]
    exact ok

/-- For conjunction the right operand runs on a nonzero left value.
For disjunction it runs on zero. -/
def needed (isAnd : Bool) (x : Int) : Prop := if isAnd then x ≠ 0 else x = 0
instance (isAnd : Bool) (x : Int) : Decidable (needed isAnd x) := by
  unfold needed
  split <;> infer_instance

def skipped (isAnd : Bool) : Int := if isAnd then 0 else 1

def source {sz sg} (isAnd : Bool) (l r : CExpr (ScopedDraft scope) (CIntType sz sg)) :
    CExpr (ScopedDraft scope) CInt32Type :=
  if isAnd then .binop CLandOp.land l r else .binop CLorOp.lor l r

def code (isAnd : Bool) (l r : statement) (left right dst : ident) (kind : IntKind) :=
  let use := normalize r right dst kind
  let skip := assign dst (skipped isAnd)
  conditionalCode l (if isAnd then use else skip) (if isAnd then skip else use) left kind

def bounds (isAnd : Bool) (l r : RStore [StepCost, Storage]) :=
  let use := normalizationCost r
  conditionalBounds l (if isAnd then use else oneStepCosts) (if isAnd then oneStepCosts else use)

@[instance_reducible] def context (isAnd : Bool) (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (lc rc : RStore ctx.rs) :=
  let use := (normalizationContext ctx extras rc).store
  conditionalContext ctx extras lc (if isAnd then use else ctx.store) (if isAnd then ctx.store else use)

theorem time (isAnd : Bool) (l r : RStore [StepCost, Storage]) (s : Nat) :
    ((bounds isAnd l r).get .head).val s = (l.get .head).val s + (r.get .head).val s + 7 := by
  cases isAnd <;> simp only [bounds, normalizationCost, Bool.false_eq_true, ite_false, ite_true, conditional_time]
  all_goals
    change _ + max _ _ + 3 = _
    simp only [oneStepCosts, costs, RStore.get, Nat.max_self]
    omega

theorem space (isAnd : Bool) (l r : RStore [StepCost, Storage]) (s : Nat) :
    let usage := (bounds isAnd l r).get (.tail .head)
    let a := l.get (.tail .head)
    let b := r.get (.tail .head)
    usage.peak.val s = max (a.peak.val s) (a.retained.val s + max (b.peak.val s) (b.retained.val s)) ∧
    usage.retained.val s = a.retained.val s + b.retained.val s := by
  have norm := conditional_space r oneStepCosts oneStepCosts s
  simp [oneStepCosts, costs, RStore.get, CResource.zero] at norm
  cases isAnd <;> simp only [bounds, normalizationCost, Bool.false_eq_true, ite_false, ite_true]
  all_goals
    rw [conditional_space _ _ _ s |>.1, conditional_space _ _ _ s |>.2]
    simp [norm.1, norm.2, oneStepCosts, costs, RStore.get, CResource.zero]

variable {I : Type u} {J : Type v}

def EntryFor (isAnd : Bool) (left : ident) (kind : IntKind)
    (size : I → Nat) (rs : J → Nat) (lp : Entry I) (rp : Entry J) (lq : I → temp_env → mem → Post) : Entry I :=
  fun i xi ge e le m => lp i xi ge e le m ∧
    ∀ tr mid mem' x, lq i le m tr mid mem' → HoldsInt mid left kind x →
      needed isAnd x → ∃ j, rs j = size i ∧ rp j xi ge e mid mem'

def Result (isAnd : Bool) (left right dst : ident) (kind : IntKind)
    (size : I → Nat) (rs : J → Nat)
    (lq : I → temp_env → mem → Post) (rq : J → temp_env → mem → Post) (i : I)
    (le : temp_env) (m : mem) : Post :=
  fun tr le' m' => ∃ first mid mem' x, lq i le m first mid mem' ∧ HoldsInt mid left kind x ∧
    if needed isAnd x then ∃ j rest last y, rs j = size i ∧ rq j mid mem' rest last m' ∧
      HoldsInt last right kind y ∧ tr = Eapp first rest ∧ le' = save dst (truth y) last
    else tr = first ∧ m' = mem' ∧ le' = save dst (skipped isAnd) mid

theorem delivers (isAnd : Bool) (left right dst : ident) (kind : IntKind)
    (size : I → Nat) (rs : J → Nat)
    (lq : I → temp_env → mem → Post) (rq : J → temp_env → mem → Post) :
    Delivers (Result isAnd left right dst kind size rs lq rq) dst .s32 := by
  rintro _ _ _ _ _ _ ⟨_,_,_,x,_,_,result⟩
  split at result
  · obtain ⟨_,_,_,y,_,_,_,_,rfl⟩ := result
    exact ⟨truth y, by unfold truth; split <;> decide, PTree.gss _ _ _⟩
  · obtain ⟨_,_,rfl⟩ := result
    exact ⟨skipped isAnd, by cases isAnd <;> decide, PTree.gss _ _ _⟩

end Logic


/-- Lower the original && or ||. Both operands may have effects.
The right operand is required only when its value is needed. -/
def certifyShortCircuitIn {sz sg} {I : Type u} {J : Type v}
    {l r : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {lProof rProof : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {size : I → Nat} {rs : J → Nat} {lp : Entry I} {rp : Entry J}
    {lq : I → temp_env → mem → Post} {rq : J → temp_env → mem → Post}
    (isAnd : Bool) (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx (Logic.source isAnd l r))
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    {lc rc : RStore ctx.rs} (left right dst : ident)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (a : Certified (estimates ctx lc) extras l lProof size lp lq)
    (b : Certified (estimates ctx rc) extras r rProof rs rp rq)
    (tested : Delivers lq left (.ofCType sz sg)) (rhs : Delivers rq right (.ofCType sz sg)) :
    Certified (Logic.context isAnd ctx extras lc rc) extras (Logic.source isAnd l r)
      (fun src code => src = Logic.source isAnd l r ∧
        code = Logic.code isAnd a.code b.code left right dst (.ofCType sz sg) ∧
        lProof l a.code ∧ rProof r b.code)
      size (Logic.EntryFor isAnd left (.ofCType sz sg) size rs lp rp lq)
      (Logic.Result isAnd left right dst (.ofCType sz sg) size rs lq rq) := by
  refine ⟨resources.transfer rfl, Logic.code isAnd a.code b.code left right dst (.ofCType sz sg),
    Logic.bounds isAnd a.bounds b.bounds, ⟨rfl,rfl,a.original,b.original⟩,?_⟩
  rintro i xi ge fn c e le m ⟨start,ready⟩
  let kind := IntKind.ofCType sz sg
  let post := Logic.Result isAnd left right dst kind size rs lq rq i le m
  have use : ∀ first mid mem' x, lq i le m first mid mem' → HoldsInt mid left kind x →
      Logic.needed isAnd x →
      Executes (required extras)
        (withExtras (Logic.normalizationCost b.bounds) (Logic.normalizationContext ctx extras rc).store)
        (size i) xi ge fn c e mid mem' (Logic.normalize b.code right dst kind)
        (fun rest => post (Eapp first rest)) := by
    intro first mid mem' x before held needed
    obtain ⟨j,eq,init⟩ := ready first mid mem' x before held needed
    have run := fun k => b.execute j xi ge fn k e mid mem' init
    rw [eq] at run
    apply Logic.normalized (ctx := ctx) (tick i) run (rhs j mid mem')
    intro rest last after y out saved
    refine ⟨first,mid,mem',x,before,held,?_⟩
    rw [ite_eq_left needed]
    exact ⟨j,rest,last,y,eq,out,saved,rfl,rfl⟩
  have skip : ∀ first mid mem' x, lq i le m first mid mem' → HoldsInt mid left kind x →
      ¬ Logic.needed isAnd x →
      Executes (required extras) (withExtras oneStepCosts ctx.store)
        (size i) xi ge fn c e mid mem' (Logic.assign dst (Logic.skipped isAnd))
        (fun rest => post (Eapp first rest)) := by
    intro first mid mem' x before held absent
    apply Logic.constant (ctx := ctx) _ (tick i)
    refine ⟨first,mid,mem',x,before,held,?_⟩
    rw [ite_eq_right absent]
    exact ⟨E0_right _,rfl,rfl⟩
  let extra := (Logic.normalizationContext ctx extras rc).store
  apply Executes.conditional (ctx := ctx) (gc := lc)
    (yc := if isAnd then extra else ctx.store) (nc := if isAnd then ctx.store else extra)
    (tick i) (a.execute i xi ge fn _ e le m start) (tested i le m)
  · intro first mid mem' x before held nz
    cases isAnd
    · exact skip first mid mem' x before held nz
    · exact use first mid mem' x before held nz
  · intro first mid mem' x before held zero
    cases isAnd
    · exact use first mid mem' x before held zero
    · exact skip first mid mem' x before held (fun nz => nz zero)

end LeanC.Native.Resource
