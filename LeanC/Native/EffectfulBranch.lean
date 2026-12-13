import LeanC.Native.CertifiedBranch

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (Eapp)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {Y : Type v} {N : Type w}

/-- A result temporary may depend on the actual trace and memory.
The promised value is read from the final temporary environment. -/
def HoldsInt (le : temp_env) (dst : ident) (kind : IntKind) (x : Int) :=
  InRange kind x ∧ PTree.get dst le = some (intValue kind x)

theorem HoldsInt.unique {le dst kind x y} (a : HoldsInt le dst kind x) (b : HoldsInt le dst kind y) :
    x = y := by
  have eq := Option.some.inj (a.2.symm.trans b.2)
  have observe := observe_int a.1
  rw [eq, observe_int b.1] at observe
  exact Option.some.inj observe.symm

def Delivers (post : I → temp_env → mem → Post) (dst : ident) (kind : IntKind) :=
  ∀ i le m tr le' m', post i le m tr le' m' → ∃ x, HoldsInt le' dst kind x

def conditionalCode (guard yes no : statement) (slot : ident) (k : IntKind) :=
  statement.Ssequence guard (Control.choose yes no (.Etempvar slot (intType k)))

def conditionalBounds (g y n : RStore [StepCost, Storage]) :=
  sequenceCost standard oneStepCosts g (selectedBounds 1 y n)

@[instance_reducible] def conditionalContext (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    (gc yc nc : RStore ctx.rs) : ScopedDraft scope :=
  estimates ctx (sequenceCost extras ctx.store gc (branchExtras extras ctx.store yc nc))

theorem conditional_time (g y n : RStore [StepCost, Storage]) (s : Nat) :
    ((conditionalBounds g y n).get .head).val s = (g.get .head).val s +
      max ((y.get .head).val s) ((n.get .head).val s) + 3 := by
  cases g with | cons t rest =>
  cases rest with | cons peak tail =>
  cases tail
  change 1 + (t.val s + (1 + (1 + max _ _))) = t.val s + max _ _ + 3
  omega

theorem conditional_space (g y n : RStore [StepCost, Storage]) (s : Nat) :
    let usage := (conditionalBounds g y n).get (.tail .head)
    let start := g.get (.tail .head)
    let yes := y.get (.tail .head)
    let no := n.get (.tail .head)
    usage.peak.val s = max (start.peak.val s)
      (start.retained.val s + max (yes.peak.val s) (no.peak.val s)) ∧
    usage.retained.val s = start.retained.val s + max (yes.retained.val s) (no.retained.val s) := by
  cases g with | cons t rest =>
  cases rest with | cons space tail =>
  cases tail
  change max 0 (0 + max (space.peak.val s) (space.retained.val s + max 0 (0 + max _ _))) = _ ∧
    0 + (space.retained.val s + (0 + max _ _)) = _
  simp [RStore.get]

theorem sequence_split {Rs : List Type} (rules : Rules Rs)
    (tc gc bc : RStore Rs) (g b : RStore [StepCost, Storage]) :
    withExtras (sequenceCost standard oneStepCosts g b) (sequenceCost rules tc gc bc) =
      sequenceCost (required rules) (withExtras oneStepCosts tc) (withExtras g gc) (withExtras b bc) := by
  cases g with | cons t rest =>
  cases rest with | cons space tail =>
  cases tail
  cases b with | cons t' rest' =>
  cases rest' with | cons space' tail' =>
  cases tail'
  rfl


/-- The guard computes a value in a temporary. For each actual result
and intermediate state, prove the selected continuation, including its
contribution to the whole trace and to every required resource. -/
theorem Executes.conditional {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    [SupportsPure extras ctx.store] {gc yc nc : RStore ctx.rs}
    {g y n : RStore [StepCost, Storage]} {size : Nat}
    {xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls} {ge : genv}
    {fn : function} {c : cont} {e : env} {le : temp_env} {m : mem}
    {guard yes no : statement} {slot : ident} {kind : IntKind} {P Q : Post}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) size)
    (test : Executes (required extras) (withExtras g gc) size xi ge fn
      (.Kseq (.Sifthenelse (.Etempvar slot (intType kind)) yes no) c) e le m guard P)
    (tested : ∀ tr mid mem', P tr mid mem' → ∃ x, HoldsInt mid slot kind x)
    (positive : ∀ first mid mem' x, P first mid mem' → HoldsInt mid slot kind x → x ≠ 0 →
      Executes (required extras) (withExtras y yc) size xi ge fn c e mid mem' yes
        (fun rest => Q (Eapp first rest)))
    (negative : ∀ first mid mem' x, P first mid mem' → HoldsInt mid slot kind x → x = 0 →
      Executes (required extras) (withExtras n nc) size xi ge fn c e mid mem' no
        (fun rest => Q (Eapp first rest))) :
    Executes (required extras)
      (withExtras (conditionalBounds g y n) (conditionalContext ctx extras gc yc nc).store)
      size xi ge fn c e le m (conditionalCode guard yes no slot kind) Q := by
  unfold conditionalContext estimates conditionalBounds
  dsimp only
  rw [sequence_split]
  apply Executes.seq tick test
  intro first mid mem' guardPost
  obtain ⟨x,held⟩ := tested _ _ _ guardPost
  have flag := temp_exact (ge := ge) (e := e) (m := mem') (intType kind) held.2
  exact Executes.selected (guardCost := ctx.store) (yesCost := yc) (noCost := nc)
    (.next (flag.step_if rfl held.1 xi fn yes no c) rfl (.done _)) (Nat.le_refl 1)
    (positive first mid mem' x guardPost held) (negative first mid mem' x guardPost held)

/-- Run the guard once. For each of its possible outcomes only the
chosen arm must be ready, in the memory and temporaries left by the
guard. The trace records the two computations in order. -/
def certifyEffectfulBranchIn {gs gb sz sg}
    {guard : CExpr (ScopedDraft scope) (CIntType gs gb)}
    {yes no : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {gProof : CExpr (ScopedDraft scope) (CIntType gs gb) → statement → Prop}
    {yProof nProof : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {size : I → Nat} {ys : Y → Nat} {ns : N → Nat}
    {gp : Entry I} {yp : Entry Y} {np : Entry N}
    {gq : I → temp_env → mem → Post} {yq : Y → temp_env → mem → Post} {nq : N → temp_env → mem → Post}
    (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx (.tern guard yes no))
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    {gc yc nc : RStore ctx.rs} (slot dst : ident)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg)
    (test : Certified (estimates ctx gc) extras guard gProof size gp gq)
    (left : Certified (estimates ctx yc) extras yes yProof ys yp yq)
    (right : Certified (estimates ctx nc) extras no nProof ns np nq)
    (tested : Delivers gq slot (.ofCType gs gb))
    (positive : Delivers yq dst (.ofCType sz sg)) (negative : Delivers nq dst (.ofCType sz sg)) :
    Certified (conditionalContext ctx extras gc yc nc) extras (.tern guard yes no)
      (fun src code => src = .tern guard yes no ∧
        code = conditionalCode test.code left.code right.code slot (.ofCType gs gb) ∧
        promoteInt (.ofCType sz sg) = .ofCType sz sg ∧
        gProof guard test.code ∧ yProof yes left.code ∧ nProof no right.code)
      size
      (fun i xi ge e le m => gp i xi ge e le m ∧
        ∀ tr mid mem' x, gq i le m tr mid mem' → HoldsInt mid slot (.ofCType gs gb) x →
          if x ≠ 0 then ∃ j, ys j = size i ∧ yp j xi ge e mid mem'
          else ∃ j, ns j = size i ∧ np j xi ge e mid mem')
      (fun i le m tr le' m' => (∃ z, HoldsInt le' dst (.ofCType sz sg) z) ∧
        ∃ first mid mem' x rest, gq i le m first mid mem' ∧ HoldsInt mid slot (.ofCType gs gb) x ∧
          tr = Eapp first rest ∧
          if x ≠ 0 then ∃ j, ys j = size i ∧ yq j mid mem' rest le' m'
          else ∃ j, ns j = size i ∧ nq j mid mem' rest le' m') := by
  refine ⟨resources.transfer rfl, conditionalCode test.code left.code right.code slot (.ofCType gs gb),
    conditionalBounds test.bounds left.bounds right.bounds,
    ⟨rfl,rfl,wide,test.original,left.original,right.original⟩, ?_⟩
  rintro i xi ge fn c e le m ⟨start,ready⟩
  apply Executes.conditional (ctx := ctx) (gc := gc) (yc := yc) (nc := nc) (tick i)
    (test.execute i xi ge fn _ e le m start) (tested i le m)
  · intro first mid mem' x guardPost held nz
    have choices := ready _ _ _ x guardPost held
    rw [ite_eq_left nz] at choices
    obtain ⟨j,eq,init⟩ := choices
    have run := left.execute j xi ge fn c e mid mem' init
    rw [eq] at run
    apply Total.weaken run
    rintro xs last ⟨⟨le',m',done,out⟩,cost⟩
    refine ⟨⟨le',m',done,positive j _ _ _ _ _ out,first,mid,mem',x,events xs,guardPost,held,rfl,?_⟩,cost⟩
    rw [ite_eq_left nz]
    exact ⟨j,eq,out⟩
  · intro first mid mem' x guardPost held off
    have choices := ready _ _ _ x guardPost held
    rw [ite_eq_right (fun nz => nz off)] at choices
    obtain ⟨j,eq,init⟩ := choices
    have run := right.execute j xi ge fn c e mid mem' init
    rw [eq] at run
    apply Total.weaken run
    rintro xs last ⟨⟨le',m',done,out⟩,cost⟩
    refine ⟨⟨le',m',done,negative j _ _ _ _ _ out,first,mid,mem',x,events xs,guardPost,held,rfl,?_⟩,cost⟩
    rw [ite_eq_right (fun nz => nz off)]
    exact ⟨j,eq,out⟩

end LeanC.Native.Resource
