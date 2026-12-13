import Examples.SourceObjects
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

namespace Examples.CopyIndex
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Static
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def delivered := (ready.covered Fin.val .nil).deliver

/-- The actual declared initializer witnesses input 2 with no preparatory stores. -/
theorem from_initializer :
    let p := Copy.linked slots.length ready.admitted
    let ge := globalenv p
    ∃ m, Genv.init_mem (image p) = some m ∧
      ∀ xi f c le, let start := state.State f delivered.val c empty_env le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State f .Sskip c empty_env out after ∧
            HoldsInt out (tempId slots.length) .u16 2 ∧
            Copy.written copy.action (data 2) (tempId 0) m after ∧
            Initialized ge (poolId slots.length 0) lit.source after (tempId 0)
              (Copy.updated lit src dst (data 2))) ∧
          events xs = E0 ∧ Budget start xs last 10 0 0 := by
  intro p ge
  obtain ⟨⟨m,init,live⟩,link⟩ := Copy.initialized slots.length ready.admitted
  have eq : element lit.source = data 2 := funext changed.1
  rw [eq] at live
  refine ⟨m,init,?_⟩
  intro xi f c le start
  apply Total.weaken (ready.implements Fin.val .nil _ standard_tick xi f c le link (PTree.gempty _ _) live)
  rintro xs last ⟨⟨_,done,write,next⟩,value,silent,bound,_⟩
  exact ⟨⟨_,_,done,value,write,next⟩,silent,bound⟩

/-- Neither client needs an instruction proof. The first uses both
writes in an index. The second uses that same body as an entry point. -/
def twiceDelivered := (twice_ready.covered Fin.val .nil).deliver

def imageProof := registered.deliverSteps twice_ready.admitted rfl rfl

theorem program_correct :
    (∃ start, initial_state imageProof.val start) ∧
    ∀ start, initial_state imageProof.val start → ∀ xi,
      Total xi (globalenv imageProof.val) start fun xs last =>
        final_state last (word 2) ∧ events xs = E0 ∧
        Initialized (globalenv imageProof.val) (poolId 0 0) lit.source
          (memoryOf last) (tempId 0) (fun _ => 2) ∧
        Budget start xs last 8 0 0 := by
  have proof := imageProof.property.1
  refine ⟨proof.1,?_⟩
  intro start initial xi
  apply Total.weaken (proof.2 start initial xi)
  rintro xs last ⟨done,quiet,_,live,cost⟩
  have exactTable : (twice.run (element lit.source)).1 = fun _ => 2 := by
    rw [show element lit.source = data 2 from funext changed.1]
    exact funext (changed_twice.1 2)
  rw [exactTable] at live
  exact ⟨done,quiet,live,cost⟩

end Examples.CopyIndex

namespace Examples.CopyIndex
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def sumDelivered := (counted.covered Fin.val .nil).deliver

theorem counted_same_code :
    sumDelivered.val = (allowed.covered Fin.val .nil).deliver.val ∧
    counted.linked = allowed.linked := counted.same_code allowed Fin.val .nil .nil

/-- Starting from [2,0,1], the producer returns 0 and then 2. Evaluating
both arguments in the initial state would give a sum of 0. -/
theorem sum_from_initializer :
    let ge := globalenv counted.linked
    ∃ m, Genv.init_mem (image counted.linked) = some m ∧
      ∀ xi f c le, let start := state.State f sumDelivered.val c empty_env le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State f .Sskip c empty_env out after ∧
            PTree.get (tempId pairSlots.length) out = some (.Vint (word 2)) ∧
            Initialized ge (poolId (pairSlots.length + IntegerSum.Kinds.length) 0)
              lit.source after (tempId 0) (fun _ => 2)) ∧
          events xs = E0 ∧ Budget start xs last 28 3 0 := by
  intro ge
  obtain ⟨m,init,run⟩ := counted.from_initializer Fin.val .nil 2 (funext changed.1)
  refine ⟨m,init,?_⟩
  intro xi f c le start
  apply Total.weaken (run xi f c le)
  rintro xs last ⟨⟨_,_,_,done,returned,_,_,_,final⟩,quiet,bound,_⟩
  rw [show Copy.afterCalls shifts IntegerSum.Kinds both (data 2) = fun _ => 2 from
    funext (ordered.2.2 2)] at final
  exact ⟨⟨_,_,done,returned,final⟩,quiet,bound⟩

namespace Mixed

def size (_ : Input) := lit.source.count

def delivered := (counted.covered size .nil).deliver

theorem same_code :
    delivered.val = (allowed.covered size .nil).deliver.val ∧
    counted.linked = allowed.linked := counted.same_code allowed size .nil .nil

/-- The result uses the two converted values. All cells end up with
the original first element, even when that value exceeds 255. -/
theorem all_tables (s : Input) :
    let ge := globalenv counted.linked
    let table := poolId (slots.length + IntegerSum.Kinds.length) 0
    ∀ m, Initialized ge table lit.source m (tempId 0) s.val →
      ∀ xi f c le, let start := state.State f delivered.val c empty_env le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State f .Sskip c empty_env out after ∧
            PTree.get (tempId slots.length) out = some (.Vint (word (result s))) ∧
            (∀ j, j < slots.length → PTree.get (tempId j) out = PTree.get (tempId j) le) ∧
            Initialized ge table lit.source after (tempId 0) (fun _ => s.val src)) ∧
          events xs = E0 ∧ Budget start xs last 25 3 0 := by
  intro ge table m init xi f c le start
  obtain ⟨_,_,_,run⟩ := counted.delivers size .nil
  apply Total.weaken (run s m init xi f c le)
  rintro xs last ⟨⟨_,_,_,done,returned,kept,_,_,final⟩,quiet,bound,_⟩
  rw [show Copy.afterCalls producers IntegerSum.Kinds pick s.val = fun _ => s.val src from
    funext (ordered s).2.2] at final
  change PTree.get _ _ = some (CompCert4Lean.Common.Values.Vint (word (convertInt .s32 (result s)))) at returned
  rw [convert_preserves (show InRange .s32 (result s) from (consume.evaluates s).range)] at returned
  exact ⟨⟨_,_,done,returned,kept,final⟩,quiet,bound⟩

/-- Both statements run against the declared initializer. The slot order
in the scope and the order in which the callee bodies run are distinct. -/
theorem from_initializer :
    let s : Input := ⟨element lit.source,initial_valid lit⟩
    (∃ m, Genv.init_mem (image counted.linked) = some m ∧
      ∀ xi f c le, counted.Execution (ctx := counting 9) size .nil (tempId 0) standard_tick s
        delivered.val (globalenv counted.linked) empty_env m xi f c le) ∧
    (∃ m, Genv.init_mem (image reversed.linked) = some m ∧
      ∀ xi f c le, reversed.Execution (ctx := constantContext slots) size .nil (tempId 0) standard_tick s
        (reversed.covered size .nil).deliver.val (globalenv reversed.linked) empty_env m xi f c le) :=
  ⟨counted.from_initializer size .nil _ rfl,reversed.from_initializer size .nil _ rfl⟩

end Mixed

end Examples.CopyIndex
