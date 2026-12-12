import LeanC.Native.VolatileStep
import LeanC.Native.StaticStorage

namespace LeanC.Native.Volatile
open LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (ident memory_chunk type_of_chunk external_function)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open LeanC.Clight.ObjectModel
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (perm_order permission)
open CompCert4Lean.Common.AST (globvar init_data init_data_list_size prog_defmap)

def global (k : ScalarKind) : globvar Ctypes.type :=
  ⟨qualifiedScalar k true, [.Init_space (zOfInt (scalarObjectBytes k))], false, true⟩

def place (id : ident) (k : ScalarKind) := expr.Evar id (qualifiedScalar k true)

theorem layout (ce : composite_env) (k : ScalarKind) :
    let ty := (global k).gvar_info
    complete_type ce ty = true ∧ type_is_volatile ty = true ∧
    access_mode ty = .By_value (scalarChunk k) ∧
    sizeof ce ty = size_chunk (scalarChunk k) ∧ alignof ce ty = size_chunk (scalarChunk k) ∧
    init_data_list_size (global k).gvar_init = size_chunk (scalarChunk k) := by
  cases k with
  | scalarInt i => cases i <;> exact ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩
  | scalarFloat f => cases f <;> exact ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

def Installed (p : Clight.program) (id : ident) (k : ScalarKind) :=
  PTree.get id (prog_defmap (Static.image p)) = some (.Gvar (global k))

structure Bound (ge : genv) (id : ident) (k : ScalarKind) (m : mem) (b : block) : Prop where
  symbol : Genv.find_symbol ge.genv_genv id = some b
  info : Genv.find_var_info ge.genv_genv b = some (global k)
  valid : Mem.valid_block m b
  permissions : ∀ off mode p, Mem.perm m b off mode p ↔
    (0 ≤ intOfZ off ∧ intOfZ off < intOfZ (size_chunk (scalarChunk k))) ∧ perm_order .Nonempty p

variable {p : Clight.program} {id : ident} {k : ScalarKind} {m : mem} {b : block} {ge : genv}

/-- Volatile global storage has extent but only Nonempty permission.
The environment supplies input values through events. -/
theorem initialized (decl : Installed p id k) (init : Genv.init_mem (Static.image p) = some m) :
    ∃ b, Bound (Clight.globalenv p) id k m b := by
  obtain ⟨b,sym,defn⟩ := (Genv.find_def_symbol _ _ _ _ _).mp decl
  have info := (Genv.find_var_info_iff _ _ _ _ _).mpr defn
  obtain ⟨allowed,upper,_⟩ := Genv.init_mem_characterization _ _ _ _ _ _ info init
  refine ⟨b,sym,info,Genv.find_var_info_not_fresh _ _ _ _ _ _ init info,?_⟩
  intro off mode perm
  rw [← (layout (PTree.empty _) k).2.2.2.2.2]
  constructor
  · exact upper off mode perm
  · rintro ⟨inside,order⟩
    exact Mem.perm_implies _ _ _ _ _ _ (Mem.perm_cur _ _ _ _ _ (allowed off inside)) order

theorem Bound.ready (bound : Bound ge id k m b) {e : env} (visible : PTree.get id e = none)
    (le : temp_env) : Place ge e le m (place id k) k id b Ptrofs.zero := by
  refine ⟨rfl, exact_global _ bound.symbol visible, bound.symbol, ?_, ?_, ?_⟩
  · change Genv.block_is_volatile ge.genv_genv b = true
    rw [Genv.block_is_volatile, bound.info]; rfl
  · intro byte h
    apply (bound.permissions _ _ _).mpr
    refine ⟨?_,.perm_refl _⟩
    change 0 ≤ intOfZ byte ∧ intOfZ byte < intOfZ (ZArith.BinInt.Z.add .Z0 (size_chunk (scalarChunk k))) at h
    rw [Layout.plus, show intOfZ .Z0 = 0 from rfl, Int.zero_add] at h
    exact h
  · exact Static.divisible (Int.dvd_zero _)

theorem Bound.no_plain_access (bound : Bound ge id k m b) (chunk : memory_chunk) (off : Z)
    (v : val) (after : mem) :
    Mem.load chunk m b off ≠ some v ∧ Mem.store chunk m b off v ≠ some after := by
  have inside : intOfZ off ≤ intOfZ off ∧ intOfZ off < intOfZ (ZArith.BinInt.Z.add off (size_chunk chunk)) := by
    rw [Layout.plus]
    exact ⟨Int.le_refl _,Int.lt_add_of_pos_right _ (CompCert4Lean.Common.Memdata.size_chunk_pos chunk)⟩
  constructor
  · intro h
    have perm := (Mem.load_valid_access _ _ _ _ _ h).1 off inside
    cases ((bound.permissions _ _ _).mp perm).2
  · intro h
    have perm := (Mem.store_valid_access_3 _ _ _ _ _ _ h).1 off inside
    cases ((bound.permissions _ _ _).mp perm).2

theorem init_exists (p : Clight.program)
    (globals : ∀ id v, (id,.Gvar v) ∈ (Static.image p).prog_defs → ∃ k, v = global k) :
    ∃ m, Genv.init_mem (Static.image p) = some m := by
  apply Genv.init_mem_exists
  intro id v mem
  obtain ⟨k,rfl⟩ := globals id v mem
  refine ⟨⟨Static.divisible (Int.dvd_zero _), trivial⟩, ?_⟩
  intro i ofs h
  cases h with
  | tail _ bad => cases bad

theorem no_public (p : Clight.program) (priv : (Static.image p).prog_public = []) (k : ScalarKind) :
    Numeric (symbols (Clight.globalenv p)) k := by
  intro _ id
  change Genv.public_symbol (Genv.globalenv (Static.image p)) id = false
  rw [Genv.public_symbol, Genv.globalenv_public, priv]
  split <;> rfl

end LeanC.Native.Volatile
