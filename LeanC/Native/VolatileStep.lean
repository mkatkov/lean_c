import LeanC.Native.VolatileEvent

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

abbrev symbols (ge : genv) := Genv.to_senv ge.genv_genv

variable {ge : genv} {e : env} {le : temp_env} {m : mem} {a rhs : expr}
    {k : ScalarKind} {id dst : ident} {b : block} {ofs : ptrofs}

/-- The evaluated lvalue must designate a live, aligned part of the
volatile block that the event will name. A bit-field has no address. -/
structure Place (ge : genv) (e : env) (le : temp_env) (m : mem)
    (a : expr) (k : ScalarKind) (id : ident) (b : block) (ofs : ptrofs) : Prop where
  ty : typeof a = qualifiedScalar k true
  loc : ExactLocation ge e le m a b ofs .Full
  symbol : (symbols ge).find_symbol id = some b
  vol : (symbols ge).block_is_volatile b = true
  valid : Mem.valid_access m (scalarChunk k) b (Ptrofs.unsigned ofs) .Nonempty

def ptrType (k : ScalarKind) := Ctypes.type.Tpointer (qualifiedScalar k true) noattr

def readCode (k : ScalarKind) (a : expr) (dst : ident) :=
  statement.Sbuiltin (some dst) (.EF_vload (scalarChunk k)) [ptrType k] [addressOf a]

def writeCode (k : ScalarKind) (a rhs : expr) :=
  statement.Sbuiltin none (.EF_vstore (scalarChunk k)) [ptrType k, qualifiedScalar k false]
    [addressOf a, rhs]

theorem Place.pointer (place : Place ge e le m a k id b ofs) :
    ExactValue ge e le m (addressOf a) (.Vptr b ofs) ∧
    Cop.sem_cast (.Vptr b ofs) (typeof (addressOf a)) (ptrType k) m = some (.Vptr b ofs) :=
  ⟨place.loc.address,rfl⟩

theorem builtin_step {args : List expr} {tys : List Ctypes.type} {values : List val}
    (arguments : ExactArgs ge e le m args tys values)
    (ef : external_function) (xi : ExternalCalls) (fn : function) (c : cont) (res : Option ident) tr next :
    step1 xi ge (.State fn (.Sbuiltin res ef tys args) c e le m) tr next ↔
      ∃ out after, external_call xi ef (symbols ge) values m tr out after ∧
        next = .State fn .Sskip c e (set_opttemp res out le) after := by
  constructor
  · intro h
    cases h with
    | step_builtin _ _ _ _ _ _ _ _ _ _ _ _ _ evaluated called =>
      cases (arguments _).mp evaluated
      exact ⟨_,_,called,rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨_,_,run,rfl⟩
    exact .step_builtin _ _ _ _ _ _ _ _ _ _ _ _ _ ((arguments _).mpr rfl) run

theorem read_step (place : Place ge e le m a k id b ofs) (numeric : Numeric (symbols ge) k)
    (xi : ExternalCalls) (fn : function) (c : cont) (dst : ident) tr next :
    step1 xi ge (.State fn (readCode k a dst) c e le m) tr next ↔
      ∃ out, Read k id ofs tr out ∧ next = .State fn .Sskip c e (PTree.set dst out le) m := by
  have args := ExactArgs.cons place.pointer.1 place.pointer.2 .nil
  unfold readCode
  rw [builtin_step args]
  constructor
  · rintro ⟨out,after,run,rfl⟩
    obtain ⟨rfl,h⟩ := (load_numeric place.symbol place.vol numeric xi).mp run
    exact ⟨out,h,rfl⟩
  · rintro ⟨out,h,rfl⟩
    exact ⟨out,m,(load_numeric place.symbol place.vol numeric xi).mpr ⟨rfl,h⟩,rfl⟩

theorem write_step {x : Int} {v : val}
    (place : Place ge e le m a k id b ofs) (range : scalarRange k x)
    (arg : ExactValue ge e le m rhs v)
    (cast : Cop.sem_cast v (typeof rhs) (qualifiedScalar k false) m = some (scalarDatum k x))
    (xi : ExternalCalls) (fn : function) (c : cont) tr next :
    step1 xi ge (.State fn (writeCode k a rhs) c e le m) tr next ↔
      tr = [output k id ofs x] ∧ next = .State fn .Sskip c e le m := by
  have args := ExactArgs.cons place.pointer.1 place.pointer.2 (.cons arg cast .nil)
  unfold writeCode
  rw [builtin_step args]
  constructor
  · rintro ⟨out,after,run,rfl⟩
    obtain ⟨rfl,rfl,rfl⟩ := (store_iff place.symbol place.vol range xi).mp run
    exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨.Vundef,m,(store_iff place.symbol place.vol range xi).mpr ⟨rfl,rfl,rfl⟩,rfl⟩

end LeanC.Native.Volatile
