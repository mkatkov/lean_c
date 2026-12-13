import LeanC.Native.StaticLoads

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

abbrev image (prog : Clight.program) := program_of_program (F := function) prog

def Installed (prog : Clight.program) (id : ident) (s : StaticLiteral) : Prop :=
  PTree.get id (prog_defmap (image prog)) = some (.Gvar (global s))

/-- The global declaration fixes the type, size and permissions. Contents
start at the declared initializer and can change on a writable table. -/
structure Initialized (ge : genv) (id : ident) (s : StaticLiteral) (m : mem) (b : block)
    (contents : Fin s.count → Int := element s) : Prop where
  symbol : Genv.find_symbol ge.genv_genv id = some b
  definition : Genv.find_var_info ge.genv_genv b = some (global s)
  valid : Mem.valid_block m b
  permissions : ∀ off mode p, Mem.perm m b off mode p ↔
    (0 ≤ intOfZ off ∧ intOfZ off < staticBytes (literalKind s.form) s.values) ∧ perm_order (access s) p
  range : ∀ i, InRange (literalKind s.form) (contents i)
  read : ∀ i, Mem.load (chunk (literalKind s.form)) m b
    (zOfInt (integerBytes (literalKind s.form) * (i.val : Int))) =
      some (intValue (literalKind s.form) (contents i))

variable {prog : Clight.program} {id : ident} {s : StaticLiteral} {m : mem} {b : block}

theorem Initialized.load {ge : genv} (h : Initialized ge id s m b) {i : Nat} {z : Int}
    (item : s.values[i]? = some z) :
    Mem.load (chunk (literalKind s.form)) m b (zOfInt (integerBytes (literalKind s.form) * (i : Int))) =
      some (intValue (literalKind s.form) z) := by
  have inside : i < s.count := by
    rw [← s.values_length]
    exact (List.getElem?_eq_some_iff.mp item).choose
  have same := Option.some.inj (item.symm.trans (element_at s ⟨i,inside⟩))
  rw [same]
  exact h.read ⟨i,inside⟩

theorem global_initialized (installed : Installed prog id s) (started : Genv.init_mem (image prog) = some m) :
    ∃ b, Initialized (Clight.globalenv prog) id s m b := by
  obtain ⟨b, sym, defn⟩ := (Genv.find_def_symbol _ _ _ _ _).mp installed
  have info := (Genv.find_var_info_iff _ _ _ _ _).mpr defn
  obtain ⟨allowed, upper, loads, _⟩ := Genv.init_mem_characterization _ _ _ _ _ _ info started
  refine ⟨b, sym, info, Genv.find_var_info_not_fresh _ _ _ _ _ _ started info, ?_, ?_, ?_⟩
  · have size := init_size (literalKind s.form) s.values
    change intOfZ (init_data_list_size (global s).gvar_init) = _ at size
    have modeEq : Genv.perm_globvar (global s) = access s := rfl
    intro off mode p
    rw [← size, ← modeEq]
    constructor
    · exact upper off mode p
    · rintro ⟨inside, order⟩
      exact Mem.perm_implies _ _ _ _ _ _ (Mem.perm_cur _ _ _ _ _ (allowed off inside)) order
  · exact fun i => values_range _ _ (List.mem_of_getElem? (element_at s i))
  · intro i
    have loaded := initialized_element (values_range s) (loads rfl) (element_at s i)
    rw [show intOfZ .Z0 = 0 from rfl, Int.zero_add] at loaded
    exact loaded

/-- A program of these declarations has an initial memory. Functions
and the number of literal definitions are unrestricted. -/
theorem init_exists (prog : Clight.program)
    (globals : ∀ id v, (id, .Gvar v) ∈ (image prog).prog_defs → ∃ s, v = global s) :
    ∃ m, Genv.init_mem (image prog) = some m := by
  apply Genv.init_mem_exists
  intro id v mem
  obtain ⟨s, rfl⟩ := globals id v mem
  exact ⟨(initializable s).1, fun sym ofs ref => False.elim ((initializable s).2 sym ofs ref)⟩

/-- A single global in an otherwise empty declaration environment gives a
witness of installability. This is a storage fragment without a main body. -/
def singleton (id : ident) (s : StaticLiteral) : Clight.program :=
  ⟨[(id, .Gvar (global s))], [], id, [], PTree.empty _, rfl⟩

theorem singleton_ready (id : ident) (s : StaticLiteral) :
    Installed (singleton id s) id s ∧ ∃ m b, Genv.init_mem (image (singleton id s)) = some m ∧
      Initialized (Clight.globalenv (singleton id s)) id s m b := by
  have installed : Installed (singleton id s) id s := by
    exact PTree.gss id (.Gvar (global s))
      (PTree.empty (CompCert4Lean.Common.AST.globdef Clight.fundef Ctypes.type))
  obtain ⟨m, init⟩ := init_exists (singleton id s) (by
    intro name v mem
    cases mem with
    | head => exact ⟨s, rfl⟩
    | tail _ later => cases later)
  obtain ⟨b, ready⟩ := global_initialized installed init
  exact ⟨installed,m,b,init,ready⟩

end LeanC.Native.Static
