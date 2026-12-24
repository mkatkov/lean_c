import LeanC.Native.IntegerCall
import LeanC.Native.ForwardBinding
import LeanC.Native.StaticPool

/-! A forwarding call binds its integer result once. The argument reads
come from the initialized frame, and the continuation uses the actual
returned datum in the resulting memory. -/
namespace LeanC.Native.Parameters
open LeanC.Clight

/-- Renaming a parameter cannot change its value. -/
theorem frame_actuals {ds : List ScalarDecl} (xs : ScalarDecl.Arguments ds) (a b : Nat) :
    actuals (frameBindings id xs a) = actuals (frameBindings id xs b) := by
  induction ds generalizing a b with
  | nil => rfl
  | cons d ds ih =>
    have same : (Binding.input (tempId a) d (xs 0)).datum =
        (Binding.input (tempId b) d (xs 0)).datum := by cases d <;> rfl
    simp only [actuals,frameBindings,List.map_cons]
    exact congr (congrArg List.cons same) (ih (fun i => xs i.succ) (a+1) (b+1))

end LeanC.Native.Parameters

namespace LeanC.CFunc.BoundCall
open LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable (b : BoundCall)

def calleeId := Static.poolId 0 b.ref.toNat
def formalStart := b.scope.length + 2
def savedId := tempId (b.globals ++ b.ds.map ScalarDecl.type).length
def destination := tempId ((b.globals ++ b.ds.map ScalarDecl.type).length + 1)
/-- Keep the addressable formals clear of the called symbol and both
temporary identifiers, even when the provider is the last global. -/
theorem formalNames :
    let names := (frameLocals id b.ds b.formalStart).map Prod.fst
    b.calleeId ∉ names ∧ b.savedId ∉ names ∧ b.destination ∉ names := by
  have before := (frame_names id b.ds b.formalStart).2
  have declared : b.globals[b.ref.toNat]? = some
      (CFunctionType b.params false b.savedType) := b.ref.declared
  have valid := (List.getElem?_eq_some_iff.mp declared).choose
  have room : b.ref.toNat < b.scope.length := by
    simp only [scope,List.length_append]
    omega
  unfold formalStart at before
  exact ⟨fun h => by have := before (0 + 1 + b.ref.toNat) h; omega,
    fun h => by have := before b.scope.length h; omega,
    fun h => by have := before (b.scope.length + 1) h; omega⟩

def callee := (deliverParameters b.provider b.ready).val

def Links (ge : genv) :=
  Resolves ge empty_env b.calleeId (.Internal b.callee) (b.ds.map scalarExprType) (intType b.k)

variable {ctx : ScopedDraft (b.globals ++ b.ds.map ScalarDecl.type)}

def lower (_ready : b.Prepared ctx) :=
  let ps := frameLocals id b.ds b.formalStart
  forwardFunction ps ps b.calleeId b.savedId (intType b.k)
    (.Sset b.destination (lowerInteger b.continuation.term.tree))
    (intType .s32) (.Etempvar b.destination (intType .s32))

def cost := Resource.costs ⟨fun _ => 11⟩
  ⟨fun _ => frameSize id b.ds + frameSize id b.ds⟩ CResource.zero

structure Implements (fn : function) : Prop where
  code : ∃ ctx, ∃ ready : b.Prepared ctx, fn = b.lower ready
  signature : type_of_fundef (.Internal fn) =
    .Tfunction (b.ds.map scalarExprType) (intType .s32) cc_default
  installed : ∀ layouts, let p := functionImage b.callee b.calleeId layouts
    (∃ m, Genv.init_mem (Static.image p) = some m) ∧ b.Links (globalenv p)
  runs : ∀ ge, b.Links ge → ∀ i initial xi n,
    Returns standard b.cost n xi ge (.Internal fn) (actuals (frameBindings id (b.inputs i) 0))
      initial (fun tr v final => tr = E0 ∧ v = intValue .s32 (b.value i) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block initial p) initial final)

theorem signature (ready : b.Prepared ctx) :
    type_of_fundef (.Internal (b.lower ready)) =
      .Tfunction (b.ds.map scalarExprType) (intType .s32) cc_default := by
  change Ctypes.type.Tfunction ((frameLocals id b.ds b.formalStart).map Prod.snd) _ _ = _
  rw [frame_types]
  rfl

private theorem saved_matches (i : b.I) (le : temp_env) :
    IntegerMatches (fun j =>
      if j = (b.globals ++ b.ds.map ScalarDecl.type).length then some (b.k,b.result i) else none)
      (PTree.set b.savedId (intValue b.k (b.result i)) le) := by
  intro j k z got
  dsimp only at got
  split at got
  · subst j
    cases got
    exact PTree.gss ..
  · contradiction

/-- Both frames are live at the inner call. Names of the caller's formals
start strictly after the callee's symbol, so direct reads cannot shadow it.
The provider's frame is gone before the continuation evaluates. -/
theorem lowering (ready : b.Prepared ctx) : b.Implements (b.lower ready) := by
  refine ⟨⟨ctx,ready,rfl⟩,b.signature ready,
    (deliverParameters b.provider b.ready).property.installed b.calleeId,?_⟩
  intro ge link i initial xi n
  have names := frame_names id b.ds b.formalStart
  have decls := frame_formals id (b.inputs i) b.formalStart
  have unique : ((frameBindings id (b.inputs i) b.formalStart).map Binding.id).Nodup := by
    rw [← Parameters.names,decls]
    exact names.1
  have absent : b.calleeId ∉ (Parameters.formals (frameBindings id (b.inputs i) b.formalStart)).map Prod.fst := by
    rw [decls]
    exact b.formalNames.1
  let ps := frameBindings id (b.inputs i) b.formalStart
  have resolved : Resolves ge empty_env b.calleeId (.Internal b.callee)
      ((Parameters.formals ps).map Prod.snd) (intType b.k) := by
    unfold ps
    rw [decls,frame_types]
    exact link
  let d := ScalarDecl.integer (.fixed b.k)
  have run := forwardReturn (ps := ps) (args := ps) (saved := b.savedId) (initial := initial)
    (ty := intType .s32) (read := .Etempvar b.destination (intType .s32))
    (next := .Sset b.destination (lowerInteger b.continuation.term.tree))
    (out := intValue .s32 (b.value i)) (size := n) (xi := xi)
    (t := ⟨fun _ => 2⟩) (a := ⟨fun _ => frameSize id b.ds⟩)
    (u := ⟨fun _ => 1⟩) (b := CResource.zero)
    (P := fun m tr v after => tr = E0 ∧ ScalarResult d (d.observe (b.result i)) v ∧
      v = intValue b.k (convertInt b.k (b.result i)) ∧
      Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after)
    unique absent (fun _ h => h) resolved (by
      intro m _
      rw [frame_actuals (b.inputs i) b.formalStart 0]
      exact (deliverParameters b.provider b.ready).property.returns i xi ge m n) (by
      rintro e m entered final _ fn k _ _ after ⟨rfl,_,rfl,kept⟩
      rw [convert_preserves (b.range i)]
      intro le _
      exact Executes.set (integer_exact (b.continuation.evaluates i)
        (b.saved_matches i (create_undef_temps [])) _ _ _)
        (standard_tick n _ _ rfl) ⟨rfl,kept,_,temp_exact _ (PTree.gss ..),rfl⟩)
  unfold ps at run
  rw [decls,frame_size,frame_actuals (b.inputs i) b.formalStart 0] at run
  change Returns standard (Resource.costs ⟨fun _ => 11⟩
    ⟨fun _ => frameSize id b.ds + max (frameSize id b.ds) 0⟩ CResource.zero) _ _ _ _ _ _ _ at run
  simp only [Nat.max_zero] at run
  exact run

end LeanC.CFunc.BoundCall
