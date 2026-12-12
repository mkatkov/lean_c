import LeanC.Native.StaticSource
import LeanC.Native.StaticIndex

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.AST (init_data init_data_size init_data_list_size globvar memory_chunk prog_defmap)

variable {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {id : ident} {s : StaticLiteral}

/-- The exact global definition for the enclosing program. Its size and
alignment are independent of the composite environment. -/
structure StorageCorrect (s : StaticLiteral) (id : ident) (g : globvar Ctypes.type) : Prop where
  definition : g = global s
  layout : ∀ ce, intOfZ (sizeof ce g.gvar_info) = staticBytes s.element.kind s.values ∧
    intOfZ (alignof ce g.gvar_info) = integerBytes s.element.kind ∧
    complete_type ce g.gvar_info = true
  extent : 0 < s.count ∧ offset s s.count ≤ 18446744073709551615
  aligned : Genv.init_data_list_aligned .Z0 g.gvar_init
  localData : ∀ sym ofs, init_data.Init_addrof sym ofs ∉ g.gvar_init
  size : intOfZ (init_data_list_size g.gvar_init) = staticBytes s.element.kind s.values
  initialized : ∀ (prog : Clight.program) m,
    PTree.get id (prog_defmap (image prog)) = some (.Gvar g) → Genv.init_mem (image prog) = some m →
    ∃ b, Initialized (Clight.globalenv prog) id s m b

theorem storage_correct (lit : CheckedStaticLiteral) (id : ident) :
    StorageCorrect lit.source id (global lit.source) := by
  have h := initializable lit.source
  refine ⟨rfl, ?_, extent lit, h.1, h.2, ?_, fun _ _ installed run => global_initialized installed run⟩
  · intro ce
    rw [← kind]
    exact array_layout ce _ _
  · rw [← kind]
    exact init_size _ _

structure LiteralCorrect (a : CExpr Γ α) (id : ident) (s : StaticLiteral)
    (g : globvar Ctypes.type) (code : expr) : Prop extends StorageCorrect s id g where
  original : resolve a = some s
  sourceType : α = s.type
  lowering : code = place id s
  targetType : typeof code = g.gvar_info
  exact : ∀ {ge e le m b}, Initialized ge id s m b → PTree.get id e = none →
    ExactLocation ge e le m code b Ptrofs.zero .Full ∧
    ExactValue ge e le m code (.Vptr b Ptrofs.zero) ∧
    ExactValue ge e le m (addressOf code) (.Vptr b Ptrofs.zero)

theorem literal_correct (a : CExpr Γ α) (lit : CheckedStaticLiteral) (id : ident)
    (same : resolve a = some lit.source) :
    LiteralCorrect a id lit.source (global lit.source) (place id lit.source) := by
  refine ⟨storage_correct lit id, same, resolve_type same, rfl, rfl, ?_⟩
  intro ge e le m b ready fresh
  have loc := global_location (le := le) (m := m) lit.source ready.symbol fresh
  exact ⟨loc, decay _ ready.symbol fresh, loc.address⟩

def indexCode (id : ident) (s : StaticLiteral) (i : Fin s.count) :=
  indexed id s (integerLiteral .u64 i.val)

structure IndexCorrect (a : CExpr Γ α) (id : ident) (s : StaticLiteral) (i : Fin s.count)
    (g : globvar Ctypes.type) (code : expr) : Prop extends StorageCorrect s id g where
  original : Selects s i a
  sourceType : α = s.element.type
  lowering : code = indexCode id s i
  targetType : typeof code = intType s.element.kind
  range : InRange s.element.kind (element s i)
  exact : ∀ {ge e le m b}, Initialized ge id s m b → PTree.get id e = none →
    ExactValue ge e le m code (intValue s.element.kind (element s i))

theorem index_correct (a : CExpr Γ α) (lit : CheckedStaticLiteral) (id : ident)
    (i : Fin lit.source.count) (selected : Selects lit.source i a) :
    IndexCorrect a id lit.source i (global lit.source) (indexCode id lit.source i) := by
  have item := element_at lit.source i
  refine ⟨storage_correct lit id, selected, selects_type selected, rfl, ?_, ?_, ?_⟩
  · rw [← kind]; rfl
  · rw [← kind]; exact values_range _ _ (List.mem_of_getElem? item)
  · intro ge e le m b ready fresh
    rw [← kind]
    exact (index_exact lit ready fresh (ix := integerLiteral .u64 i.val) rfl
      (integerLiteral_exact .u64 i.val) item).2

end LeanC.Native.Static
