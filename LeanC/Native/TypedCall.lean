import LeanC.Native.Arguments
import LeanC.Func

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

/-- The resolved slot is unique at this identifier. Function signatures
use the original argument scope, return type and variadic flag. -/
def MapsSlot (symbols : Nat → Option ident) (slot : Nat) (id : ident) :=
  symbols slot = some id ∧ ∀ other, symbols other = some id → other = slot

@[instance_reducible] def invocationContext (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (body : RStore ctx.rs) :=
  estimates ctx (invocationCost extras ctx.store body)

theorem invocation_split {Rs : List Type} (extras : Rules Rs) (tick body : RStore Rs)
    (a : RStore [StepCost, Storage]) :
    withExtras (invocationCost standard oneStepCosts a) (invocationCost extras tick body) =
    invocationCost (required extras) (withExtras oneStepCosts tick) (withExtras a body) := by
  cases a with | cons t rest =>
  cases rest with | cons space tail =>
  cases tail
  rfl

/-- Additional target requirements must hold across dispatch, the
body and resumption together. Source prices are checked separately. -/
def KeepsCall (ctx : ScopedDraft scope) (extras : Rules ctx.rs) :=
  ∀ n s xs t, extras.Holds (invocationCost extras ctx.store ctx.store) n s xs t →
    extras.Holds ctx.store n s xs t

namespace Arguments

variable {d : ScalarDecl}

def source (as : Arguments ctx extras size params) (f : CFunc)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType params false d.type))
    (agrees : f.signature = CFunctionType params false d.type) : CExpr (ScopedDraft scope) d.type :=
  f.invoke callee agrees as.terms

@[instance_reducible] def context (as : Arguments ctx extras size params) (body : RStore ctx.rs) :=
  estimates ctx (as.extra (invocationContext ctx extras body).store)

/-- These projections only inspect the LeanC argument terms and contract. -/
theorem projections (as : Arguments ctx extras size params) (f : CFunc)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType params false d.type))
    (agrees : f.signature = CFunctionType params false d.type) (n : Nat) :
    let src := as.source (d := d) f callee agrees
    let times := List.ofFn fun i => @exprTimeFn _ _ (ts.get i) (params.witnessAt i) (as.terms i) n
    let cells := List.ofFn fun i => @exprMemFn _ _ (ts.get i) (params.witnessAt i) (as.terms i) n
    exprTimeFn src n = times.sum + f.declaredTime n + 1 ∧
    exprMemFn src n = cells.foldr Nat.max (f.declaredMem n) := ⟨rfl,rfl⟩

/-- The older program traversal can now inspect every nested call,
including calls hidden inside converted arguments. -/
theorem nested (as : Arguments ctx extras size params) (f : CFunc)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType params false d.type))
    (agrees : f.signature = CFunctionType params false d.type)
    (i : Fin ts.length) (site : CallSite)
    (found : site ∈ @exprCalls _ _ (ts.get i) (params.witnessAt i) (as.terms i)) :
    site ∈ exprCalls (as.source (d := d) f callee agrees) ∧
    site.slot ∈ exprNested (as.source (d := d) f callee agrees) := by
  let calls := List.ofFn fun j => @exprCalls _ _ (ts.get j) (params.witnessAt j) (as.terms j)
  have mem : site ∈ calls.flatten :=
    List.mem_flatten.mpr ⟨_,List.mem_ofFn.mpr ⟨i,rfl⟩,found⟩
  exact ⟨.tail _ mem,List.mem_map.mpr ⟨site,mem,rfl⟩⟩

abbrev Requires (I : Type u) := I → ExternalCalls → genv → List val → mem → Prop
abbrev Ensures (I : Type u) := I → List val → mem → ReturnPost

def Result (as : Arguments ctx extras size params) (d : ScalarDecl) (dst : ident)
    (post : Ensures I) (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr last after => ∃ first mid mem' vs rest x,
    as.Eval i le m first mid mem' vs ∧ scalarRange d.kind x ∧
    post i vs mem' rest (scalarDatum d.kind x) after ∧
    tr = Eapp first rest ∧ last = PTree.set dst (scalarDatum d.kind x) mid

theorem delivers (as : Arguments ctx extras size params) (k : IntKind) (dst : ident) (post : Ensures I) :
    Delivers (as.Result (.integer (.fixed k)) dst post) dst k := by
  rintro _ _ _ _ _ _ ⟨_,_,_,_,_,x,_,range,_,_,rfl⟩
  exact ⟨x,range,PTree.gss _ _ _⟩

end Arguments

/-- Any finite list of certified scalar operands. Link the function,
run the operands left to right, convert the saved results according to
the parameter list and feed those exact values to the callee proof. -/
def certifyCallIn {d : ScalarDecl} (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    (size : I → Nat) (symbols : Nat → Option ident) (f : CFunc) (id dst : ident)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType params false d.type))
    (agrees : f.signature = CFunctionType params false d.type) (as : Arguments ctx extras size params)
    (resources : CExpr.ResourceProof ctx (as.source (d := d) f callee agrees))
    (accounted : f.Accounted ctx callee.toNat)
    (fd : fundef) (named : MapsSlot symbols callee.toNat id)
    (signature : type_of_fundef fd = .Tfunction as.types (scalarExprType d) cc_default)
    (base : RStore [StepCost, Storage]) (extra : RStore ctx.rs)
    (pre : Arguments.Requires I) (post : Arguments.Ensures I)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (body : ∀ i xi g vs m, pre i xi g vs m →
      Returns (required extras) (withExtras base extra) (size i) xi g fd vs m (post i vs m))
    (result : ∀ i vs m tr v after, post i vs m tr v after →
      ∃ z, scalarRange d.kind z ∧ v = scalarDatum d.kind z) :
    Certified (as.context extra) extras (as.source (d := d) f callee agrees)
      (fun src code => src = as.source (d := d) f callee agrees ∧ as.origins ∧ MapsSlot symbols callee.toNat id ∧
        type_of_fundef fd = .Tfunction as.types (scalarExprType d) cc_default ∧
        f.Accounted ctx callee.toNat ∧ code = as.wrap (callCode (some dst) id as.types (scalarExprType d) as.registers))
      size (fun i xi g e le m => Resolves g e id fd as.types (scalarExprType d) ∧
        as.Ready i xi g e le m ∧
        ∀ first mid mem' vs, as.Eval i le m first mid mem' vs → pre i xi g vs mem')
      (as.Result d dst post) := by
  refine ⟨resources.transfer rfl, _,as.bounds (invocationCost standard oneStepCosts base),
    ⟨rfl,as.original,named,signature,accounted,rfl⟩,?_⟩
  rintro i xi g fn k e le m ⟨linked,ready,permitted⟩
  apply Arguments.execute (as := as) (i := i) (base := invocationCost standard oneStepCosts base)
    (more := (invocationContext ctx extras extra).store) (tick i) ready
  intro first mid mem' vs ev
  have run := body i xi g vs mem' (permitted _ _ _ _ ev)
  unfold invocationContext estimates
  dsimp only
  rw [invocation_split]
  apply Executes.call (tick i) linked (ev.exact g e) run
  intro rest v after out
  obtain ⟨x,range,rfl⟩ := result _ _ _ _ _ _ out
  exact ⟨first,mid,mem',vs,rest,x,ev,range,out,rfl,rfl⟩

end LeanC.Native.Resource

namespace LeanC.CExpr.ComputesScalar
open LeanC.Native CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)

/-- Read the direct calls in textual order, including both arms. Reject
statements outside this fragment. This observes the actual Clight body. -/
def directCalls : statement → Option (List ident)
  | .Sset _ _ | .Sassign _ _ | .Sreturn _ => some []
  | .Scall _ (.Evar id _) _ => some [id]
  | .Ssequence a b | .Sifthenelse _ a b =>
    match directCalls a, directCalls b with
    | some left, some right => some (left ++ right)
    | _, _ => none
  | _ => none

theorem calls_seq {a b : statement} {l r : List ident}
    (left : directCalls a = some l) (right : directCalls b = some r) :
    directCalls (.Ssequence a b) = some (l ++ r) := by
  rw [directCalls,left,right]

theorem calls_choose {a b : statement} {l r : List ident}
    (left : directCalls a = some l) (right : directCalls b = some r) (v : expr) :
    directCalls (Control.choose a b v) = some (l ++ r) := by
  rw [Control.choose,directCalls,left,right]

/-- A pure control tree cannot introduce a call into either arm.
The continuation may emit further tests, but must itself be call-free. -/
theorem control_calls {Γ : Type u} [CContext Γ] {sz sg} {a : CExpr Γ (CIntType sz sg)}
    (tree : Control a) (use : expr → statement) (pure : ∀ x, directCalls (use x) = some []) :
    directCalls (tree.emit use) = some [] := by
  induction tree generalizing use with
  | leaf | integer | scalar => exact pure _
  | cast _ _ ih => exact ih _ (fun _ => pure _)
  | tern _ _ _ _ guard yes no =>
    exact guard _ (calls_choose (yes use pure) (no use pure))
  | land _ _ l r =>
    exact l _ (calls_choose (r _ (calls_choose (pure _) (pure _))) (pure _))
  | lor _ _ l r =>
    exact l _ (calls_choose (pure _) (r _ (calls_choose (pure _) (pure _))))

end LeanC.CExpr.ComputesScalar
