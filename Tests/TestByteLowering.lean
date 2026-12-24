import LeanC.Native.StaticPool
import Tests.TestLocalByte
import Tests.TestLocalLowering
import LeanC.Native.IntegerCall
import LeanC.Native.SavedArguments

/-! The same Clight call and assignment rule works for every checked
integer continuation over a saved byte. -/
namespace Tests.LocalByte
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Contracts
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.IntegerCall
open LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open TestImportBindings (Pair projection verifiedPair)
open Tests.ProviderBehavior (params byte)

def providerCode (right : Bool) :=
  deliverParameters (projection right) (verifiedPair right).prepared

def image (right : Bool) (layouts : program) :=
  functionImage (providerCode right).val (Static.poolId 0 0) layouts

def actualCode := (params.map scalarExprType).mapIdx fun i ty => expr.Etempvar (tempId (1+i)) ty

def held (right : Bool) (xs : Pair) (le : temp_env) :=
  SavedArguments.saved le (Arguments.slots (call right)) (actuals (frameBindings id xs 0))

theorem realizable (right : Bool) (xs : Pair) : ∃ le, held right xs le := by
  let le := PTree.set (tempId 2) (intValue .u8 (xs 1).val)
    (PTree.set (tempId 1) (intValue .u8 (xs 0).val) (PTree.empty val))
  refine ⟨le,?_⟩
  unfold held
  rw [inputs]
  exact ⟨(PTree.gso _ _ (by decide : tempId 1 ≠ tempId 2)).trans (PTree.gss ..),PTree.gss ..,trivial⟩

def temp (right : Bool) := tempId (saved right).toNat

variable {out : Byte → Int} {right : Bool} {use : Consumer right out}
    {c : Scalar.Spec params byte} {t m cap : Nat}

def codeWith (right : Bool) (use : Consumer right out) (dst : ident) (args : List expr) :=
  statement.Ssequence
    (callCode (some (temp right)) (Static.poolId 0 0) (params.map scalarExprType)
      (scalarExprType byte) args)
    (.Sset dst (lowerInteger (use (saved right)).term.tree))

def code (right : Bool) (use : Consumer right out) (dst : ident) := codeWith right use dst actualCode

def cost := sequenceCost standard pureCosts
  (invocationCost standard pureCosts (costsFor (frameSize id params))) pureCosts

theorem saved_matches {ss : List Type} (ref : Ref ss) (x : Byte) {le : temp_env}
    (ok : PTree.get (tempId ref.toNat) le = some (intValue .u8 x.val)) :
    IntegerMatches (env ref x) le := by
  intro i k z got
  simp only [env] at got
  split at got
  · subst i
    cases got
    exact ok
  · contradiction

private theorem executeWith (xs : Pair) (dst : ident) {ge : genv}
    {e : CompCert4Lean.Cfrontend.Clight.env} {le : temp_env} {mem0 : mem} {args : List expr}
    (resolved : Resolves ge empty_env (Static.poolId 0 0) (.Internal (providerCode right).val)
      (params.map scalarExprType) (scalarExprType byte))
    (visible : PTree.get (Static.poolId 0 0) e = none)
    (actual : ExactArgs ge e le mem0 args (params.map scalarExprType)
      (actuals (frameBindings id xs 0))) (xi : ExternalCalls) (fn : function) (k : cont) (n : Nat) :
    Executes standard cost n xi ge fn k e le mem0
      (codeWith right use dst args) (fun tr last after => tr = E0 ∧
        PTree.get dst last = some (intValue .s32 (out (answer right xs))) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block mem0 p) mem0 after) := by
  have link : Resolves ge e (Static.poolId 0 0) (.Internal (providerCode right).val)
      (params.map scalarExprType) (scalarExprType byte) := ⟨resolved.1,visible,resolved.2.2⟩
  have run := (providerCode right).property.returns xs xi ge mem0 n
  apply LocalLowering.bind (temp right)
    (Executes.call (dst := some (temp right)) (standard_tick _) link
      actual run (fun _ _ _ done => ⟨_,rfl,done⟩))
  rintro _ v after ⟨rfl,_,bits,kept⟩ got
  change v = intValue .u8 (convertInt .u8 (answer right xs).val) at bits
  rw [convert_preserves (answer right xs).property] at bits
  subst v
  have agree := saved_matches (saved right) (answer right xs) got
  exact Executes.set (integer_exact ((use (saved right)).evaluates _) agree _ _ _)
    (standard_tick n _ _ rfl) ⟨rfl,PTree.gss ..,kept⟩

/-- The evaluator determines the observable answer. In the target,
the provider frame may allocate and free memory, but keeps every old block. -/
theorem Checked.agreement (checked : Checked right use c t m cap) (xs : Pair)
    (layouts : program) (dst : ident) :
    (∃ initial, CompCert4Lean.Common.Globalenvs.Genv.init_mem
      (Static.image (image right layouts)) = some initial) ∧
    (∃ le, held right xs le) ∧
    ∃ z, eval right use xs = some z ∧ (spec right use c).ensures xs () z () ∧
      ∀ (le : temp_env), held right xs le → ∀ (mem0 : mem) (xi : ExternalCalls)
        (fn : function) (k : cont) (n : Nat),
      Executes standard cost n xi (globalenv (image right layouts)) fn k empty_env le mem0
        (code right use dst) (fun tr last after => tr = E0 ∧
          PTree.get dst last = some (intValue .s32 z) ∧
          Mem.unchanged_on (fun p _ => Mem.valid_block mem0 p) mem0 after) := by
  have impl := (providerCode right).property
  obtain ⟨init,link⟩ := impl.installed (Static.poolId 0 0) layouts
  refine ⟨init,realizable right xs,_,eval_eq right use xs,⟨_,checked.result xs,rfl⟩,?_⟩
  intro le args mem0 xi fn k n
  have actual : SavedArguments.argumentsMatch (Arguments.slots (call right)) actualCode
      ((frameBindings id xs 0).map Binding.type) := by
    rw [inputs]
    exact ⟨.scalar byte,rfl,.scalar byte,rfl,trivial⟩
  exact executeWith xs dst link (PTree.gempty _ _) (SavedArguments.saved_exact _ actual args)
    xi fn k n

theorem Checked.preserves (checked : Checked right use c t m cap) (xs : Pair)
    (layouts : program) (dst : ident) {le : temp_env} (actual : held right xs le)
    (mem0 : mem) (xi : ExternalCalls) (fn : function) (k : cont) (n : Nat) :
    LocalLowering.Agrees (eval right use xs) dst cost n xi (globalenv (image right layouts))
      fn k empty_env le mem0 (code right use dst) := by
  obtain ⟨_,_,_,value,_,execute⟩ := checked.agreement xs layouts dst
  exact LocalLowering.agrees value (execute le actual mem0 xi fn k n)
    (fun _ _ _ h => ⟨h.1,h.2.1⟩)

private theorem undef (decls : List (ident × CompCert4Lean.Cfrontend.Ctypes.type)) (i : ident) :
    PTree.get i (create_undef_temps decls) ≠ some (intValue .u8 z) := by
  induction decls with
  | nil => erw [create_undef_temps,PTree.gempty]; simp
  | cons d rest ih =>
    obtain ⟨j,ty⟩ := d
    rw [create_undef_temps]
    by_cases eq : i = j
    · subst j
      erw [PTree.gss]
      intro bad
      cases bad
    · erw [PTree.gso _ _ eq]
      exact ih

/-- A verified statement expecting saved variables cannot be used as a
function body by simply wrapping it in a prototype. This holds for every
choice of temporary declarations, argument list and initial memory. -/
theorem entry_is_not_held {ge : genv} {fn : function} {vs : List val}
    {before after : mem} {e : CompCert4Lean.Cfrontend.Clight.env} {le : temp_env}
    (entry : function_entry1 ge fn vs before e le after) (right : Bool) (xs : Pair) :
    ¬ held right xs le := by
  cases entry with
  | intro _ _ _ _ init =>
    subst le
    unfold held
    rw [inputs]
    exact fun h => undef (z := (xs 0).val) _ (tempId 1) h.1

end Tests.LocalByte
