import LeanC.Native.CallIndex
import Examples.SourceCall
import LeanC.Construction
import Examples.NativeArrayField

namespace Examples.NativeArrayAfter
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Native.Parameters
open Examples.NativeArrayField
open Examples.SourceCall (identityBody identityReady identityIndex monitoredLimits)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def size (_ : Input) := 32

local instance (b : Nat) : Supports (frameHistory b) rules monitoredLimits.store :=
  inferInstanceAs (Supports (frameHistory b) Examples.NativeVolatile.rules (Examples.NativeVolatile.ctx 0).store)

private theorem tick (n : Nat) : Tick (required rules) (withExtras oneStepCosts monitoredLimits.store) n := by
  intro s t same
  have h := standard_tick n s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

def fetch (vs : Values) := (identityIndex vs).assign size rules tick

theorem costs (vs : Values) (n : Nat) :
    (identityReady.assign size .nil (tempId 5)).steps.val n = 8 ∧ (fetch vs).steps.val n = 11 ∧
    (fetch vs).space.peak.val n = 4 ∧ (fetch vs).space.retained.val n = 0 :=
  ⟨rfl,rfl,rfl,rfl⟩

def linked := IntegerCall.linked identityBody (tempId 5) layouts
abbrev linkedEnv := globalenv linked

theorem resolves {initial e m} (allocated : alloc_variables linkedEnv empty_env initial locals e m) :
    Resolves linkedEnv e (tempId 5) (.Internal (IntegerCall.fn identityBody)) [intType .s32] (intType .s32) :=
  IntegerCall.resolves identityBody layouts
    (frame_lookup allocated (by change tempId 5 ∉ [tempId 0]; simp; decide))

/-- The callee allocates and frees its own parameter. The caller's
array is still readable on return and can be released afterwards. -/
theorem all_inputs (vs : Values) (initial : mem) :
    ∃ e m next, alloc_variables linkedEnv empty_env initial locals e m ∧
      fillArray element initial.nextblock 6 (data vs) m (List.finRange 3) = some next ∧
      ∀ x xi fn k, let start := state.State fn (fetch vs).code k e (temps x) next
        Total xi linkedEnv start fun xs last =>
          (∃ le after released,
            last = .State fn .Sskip k e le after ∧
            HoldsInt le (tempId 4) .u16 (data vs (index x)) ∧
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
  have matchInput : IntegerMatches ((bindings x).inScope slots) (temps x) :=
    fun j t v found => matched x j t v (IntegerBindings.inScope_slot found).2
  have entry := (identityIndex vs).ready size rules tick xi (resolves allocated) matchInput (init (index x))
  apply ((fetch vs).guarantees x xi linkedEnv fn k e (temps x) next entry).weaken
  · rintro xs last ⟨⟨_,after,eq,_,_,_,_,⟨_,same,_,rfl,rfl⟩,range,rfl,_⟩,budget,cap,_⟩
    obtain ⟨released,free⟩ := initialized_frame_releases (initialized := after) allocated unique
      (fun b off perm => Mem.perm_unchanged_on _ _ _ _ _ _ _ same
        (Mem.perm_valid_block _ _ _ _ _ (kept b off _ _ perm)) (kept b off _ _ perm))
    refine ⟨⟨_,_,_,eq,⟨range,PTree.gss _ _ _⟩,same,free,?_⟩,budget,Nat.eq_zero_of_le_zero cap⟩
    intro i ts v
    exact live.element_after_release plain path.targetType small free i
      (plain.index_range live.range small i) rfl (integerLiteral_exact .u64 i.val) v

end Examples.NativeArrayAfter
