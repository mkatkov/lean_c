import LeanC.Construction
import Examples.NativeArrayField

namespace Examples.NativeArrayAfter
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Native.Parameters
open Examples.NativeArrayField
open Examples.NativeVolatile (tick signed)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def identityFn : function :=
  ⟨intType .s32,cc_default,[(tempId 10,intType .s32)],[],[],
    .Sreturn (some (localPlace (tempId 10) (intType .s32)))⟩

def pre : Arguments.Requires Input := fun x _ _ vs _ =>
  vs = [intValue .s32 (index x).val]

def post : Arguments.Ensures Input := fun x _ m tr v after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    v = intValue .s32 (index x).val

theorem returns (x : Input) (xi : ExternalCalls) (g : genv) (vs : List val) (m : mem)
    (ok : pre x xi g vs m) :
    Returns (required rules) (withExtras (costsFor 4) ctx.store) 32 xi g
      (.Internal identityFn) vs m (post x vs m) := by
  cases ok
  let param : Binding := ⟨tempId 10,signed,(index x).val,(selected x).range⟩
  have names : ([param].map Binding.id).Nodup := List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩
  obtain ⟨e,allocated,next,after,frame⟩ := frame_exists g m names
  have read : ExactValue g e (create_undef_temps []) next
      (localPlace (tempId 10) (intType .s32)) (intValue .s32 (index x).val) :=
    frame.bound.read (a := param) (.head _) _
  letI : Supports (frameHistory 4) rules ctx.store :=
    inferInstanceAs (Supports (frameHistory 4) Examples.NativeVolatile.rules (Examples.NativeVolatile.ctx 0).store)
  exact frame.returns (ctx := ctx) (extras := rules) (bytes := 4) (ty := intType .s32)
    (out := intValue .s32 (index x).val) (post := post x _ m) rfl read rfl
    ⟨rfl,frame.preserves,rfl⟩ 32 xi

def symbols (name : String) : Option ident :=
  if name = "identity" then some (tempId 9) else none

theorem named : Names symbols "identity" (tempId 9) := by
  refine ⟨rfl,?_⟩
  intro other h
  unfold symbols at h
  split at h
  · assumption
  · contradiction

def size (_ : Input) := 32

def guard := certifyControlIn (resources := sourceResources) ctx rules size (bindings := bindings)
  (answer := fun x => (index x).val) (tests := fun _ => 1) guardIndex (tempId 2) selected fresh

def actual := Argument.integer (ctx := ctx) (extra := ctx.store) (extras := rules) (size := size)
  .s32 (tempId 2) guard (by
    rintro x _ _ _ _ _ ⟨_,_,_,rfl⟩
    exact ⟨_,(selected x).range,PTree.gss _ _ _⟩)

abbrev params := CVarScope.cons CInt32Type .nil
def args : Arguments ctx rules size params := .cons actual .nil
def prototype : CFunctionType params false CInt32Type := .mk
def identityContract :=
  let value : CExpr (ScopedDraft [CInt32Type]) CInt32Type := .var ⟨0,rfl⟩
  mkFuncWithBody "identity" value (returnTime (exprTimeCost value)).val (fun _ => 1)
    ⟨fun _ => Nat.le_succ _,fun _ => Nat.zero_le _⟩

def call := certifyCallIn (resources := sourceResources) (d := signed) ctx rules size symbols identityContract (tempId 9) (tempId 4)
  prototype args (.Internal identityFn) named rfl (costsFor 4) ctx.store pre post
  (fun _ => tick) returns (by rintro x _ _ _ _ _ ⟨_,_,rfl⟩; exact ⟨_,(selected x).range,rfl⟩)

def arg := Argument.integer (ctx := ctx) (extras := rules) (extra := (args.context ctx.store).store)
  (size := size) .s32 (tempId 4) call (args.delivers .s32 _ post)

def fetch (vs : Values) := certifyArrayAfterIn (resources := sourceResources) path arg (tempId 5)
  (fun x _ _ tr _ _ j z => tr = E0 ∧ j = index x ∧ z = data vs j) (fun _ => tick) small plain

theorem costs (vs : Values) (n : Nat) :
    call.steps.val n = 8 ∧ (fetch vs).steps.val n = 11 ∧
    (fetch vs).space.peak.val n = 4 ∧ (fetch vs).space.retained.val n = 0 ∧
    ((Index.context arg).store.get .head).count = 0 := ⟨rfl,rfl,rfl,rfl,rfl⟩


theorem eval {x le m tr last after vs} (h : args.Eval x le m tr last after vs) :
    tr = E0 ∧ after = m ∧ vs = [intValue .s32 (index x).val] := by
  obtain ⟨_,_,_,_,_,_,⟨⟨rfl,rfl,_,rfl⟩,y,held,rfl⟩,⟨rfl,rfl,rfl,rfl⟩,_,rfl,rfl⟩ := h
  have eq := held.unique (y := (index x).val) ⟨(selected x).range,PTree.gss _ _ _⟩
  subst y
  rw [convert_preserves (show InRange .s32 (index x).val from (selected x).range)]
  exact ⟨rfl,rfl,rfl⟩

theorem ready {x : Input} {g e m}
    (link : Resolves g e (tempId 9) (.Internal identityFn) args.types (intType .s32))
    (xi : ExternalCalls) : arg.pre x xi g e (temps x) m := by
  refine ⟨link,⟨matched x,?_⟩,fun _ _ _ _ ev => (eval ev).2.2⟩
  intro _ _ _ _ _
  refine ⟨trivial,?_⟩
  rintro _ _ _ _ ⟨_,rfl,_,_⟩
  rfl

theorem result {x le m tr last after z} (run : arg.post x le m tr last after z) :
    tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧ z = (index x).val := by
  obtain ⟨⟨_,_,_,_,_,_,ev,_,⟨rfl,same,returned⟩,rfl,rfl⟩,y,held,rfl⟩ := run
  obtain ⟨rfl,rfl,_⟩ := eval ev
  have eq := held.unique (y := (index x).val)
    ⟨(selected x).range,(PTree.gss _ _ _).trans (congrArg some returned)⟩
  subst y
  exact ⟨rfl,same,convert_preserves (selected x).range⟩

def linked : program :=
  { layouts with prog_defs := [(tempId 9,.Gfun (.Internal identityFn))], prog_public := [tempId 9] }

abbrev linkedEnv := globalenv linked

theorem resolves {initial e m} (allocated : alloc_variables linkedEnv empty_env initial locals e m) :
    Resolves linkedEnv e (tempId 9) (.Internal identityFn) args.types (intType .s32) :=
  ⟨rfl,frame_lookup allocated (by change tempId 9 ∉ [tempId 0]; simp; decide),tempId 0,rfl,rfl⟩


/-- The callee allocates and frees its own parameter. The caller's
array is still readable on return and can be released afterwards. -/
theorem all_inputs (vs : Values) (initial : mem) :
    ∃ e m next, alloc_variables linkedEnv empty_env initial locals e m ∧
      fillArray element initial.nextblock 6 (data vs) m (List.finRange 3) = some next ∧
      ∀ x xi fn k, let start := state.State fn (fetch vs).code k e (temps x) next
        Total xi linkedEnv start fun xs last =>
          (∃ le after released,
            last = .State fn .Sskip k e le after ∧
            HoldsInt le (tempId 5) .u16 (data vs (index x)) ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block next b) next after ∧
            Mem.free_list after (blocks_of_env linkedEnv e) = some released ∧
            ∀ (i : Fin 3) ts (v : val), ¬eval_expr linkedEnv e ts released
              (indexedField element checked.val.2.2 (integerLiteral .u64 i.val)) v) ∧
          Budget start xs last 11 4 0 ∧ (events xs).length = 0 := by
  obtain ⟨e,m,allocated⟩ := allocate_frame linkedEnv empty_env initial locals
  have unique : (locals.map Prod.fst).Nodup := List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩
  have valid (i : Fin 3) : scalarRange element.kind (data vs i) := by
    change 0 ≤ ((vs i).val : Int) ∧ ((vs i).val : Int) < 65536
    omega
  obtain ⟨off,next,_,placed,stored,live,_,kept,init⟩ := path.initialize_array small plain
    (pos := 0) rfl allocated unique rfl (data vs) valid
  cases Option.some.inj (placed.symm.trans layout.2)
  refine ⟨e,m,next,allocated,stored,?_⟩
  intro x xi fn k start
  apply ((fetch vs).guarantees x xi linkedEnv fn k e (temps x) next
    ⟨ready (resolves allocated) xi,?_⟩).weaken
  · rintro xs last ⟨⟨_,after,eq,_,_,_,out,⟨_,rfl,rfl⟩,range,rfl,_⟩,budget,cap,_⟩
    have same := (result out).2.1
    obtain ⟨released,free⟩ := initialized_frame_releases (initialized := after) allocated unique
      (fun b off perm => Mem.perm_unchanged_on _ _ _ _ _ _ _ same
        (Mem.perm_valid_block _ _ _ _ _ (kept b off _ _ perm)) (kept b off _ _ perm))
    refine ⟨⟨_,_,_,eq,⟨range,PTree.gss _ _ _⟩,same,free,?_⟩,budget,Nat.eq_zero_of_le_zero cap⟩
    intro i ts v
    exact live.element_after_release plain path.targetType small free i
      (plain.index_range live.range small i) rfl (integerLiteral_exact .u64 i.val) v
  · intro _ _ _ _ out
    obtain ⟨silent,same,answer⟩ := result out
    exact ⟨index x,answer,_,⟨silent,rfl,rfl⟩,(init _).unchanged same⟩

end Examples.NativeArrayAfter
