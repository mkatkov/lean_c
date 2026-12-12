import LeanC.Native.HeapTransitions
import LeanC.Native.FieldEvaluation
import LeanC.Native.CertifiedExpression

namespace LeanC.Native.Resource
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
open LeanC.Clight.FloatModel
open CompCert4Lean.Common.AST (memory_chunk)
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)
open CompCert4Lean.Common.AST (cc_default external_function)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0 external_call)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open LeanC.Native.Heap (ExactCall)

variable {ge : genv} {e : env} {le : temp_env} {m after : mem}
    {args : List expr} {tys : List Ctypes.type} {values : List val} {out : val}
    {ef : external_function} {ret : Ctypes.type} {id : ident} {xi : ExternalCalls}

def ExactArgs (ge : genv) (e : env) (le : temp_env) (m : mem)
    (args : List expr) (tys : List Ctypes.type) (values : List val) :=
  ∀ vs, eval_exprlist ge e le m args tys vs ↔ vs = values

theorem ExactArgs.nil : ExactArgs ge e le m [] [] [] := by
  intro vs
  constructor
  · intro run; cases run; rfl
  · rintro rfl; exact .nil

theorem ExactArgs.cons {a : expr} {ty : Ctypes.type} {v v' : val}
    (eval : ExactValue ge e le m a v) (cast : Cop.sem_cast v (typeof a) ty m = some v')
    (rest : ExactArgs ge e le m args tys values) :
    ExactArgs ge e le m (a :: args) (ty :: tys) (v' :: values) := by
  intro vs
  constructor
  · intro run
    cases run with
    | cons _ _ _ _ _ _ _ first converted others =>
      cases (eval _).mp first
      cases Option.some.inj (cast.symm.trans converted)
      rw [(rest _).mp others]
  · rintro rfl
    exact .cons _ _ _ _ _ _ _ ((eval _).mpr rfl) cast ((rest _).mpr rfl)

/-- The function must resolve to the expected external definition, and
a local object must not shadow its symbol. -/
def Linked (ge : genv) (e : env) (id : ident) (ef : external_function)
    (tys : List Ctypes.type) (ret : Ctypes.type) :=
  PTree.get id e = none ∧ ∃ b, Genv.find_symbol ge.genv_genv id = some b ∧
    Genv.find_funct ge.genv_genv (.Vptr b Ptrofs.zero) = some (.External ef tys ret cc_default)

def callCode (dst : Option ident) (id : ident) (tys : List Ctypes.type)
    (ret : Ctypes.type) (args : List expr) : statement :=
  .Scall dst (.Evar id (.Tfunction tys ret cc_default)) args

def Resolves (ge : genv) (e : env) (id : ident) (fd : Clight.fundef)
    (tys : List Ctypes.type) (ret : Ctypes.type) :=
  type_of_fundef fd = .Tfunction tys ret cc_default ∧
  PTree.get id e = none ∧ ∃ b, Genv.find_symbol ge.genv_genv id = some b ∧
    Genv.find_funct ge.genv_genv (.Vptr b Ptrofs.zero) = some fd

theorem resolved_entry {fd : Clight.fundef} (linked : Resolves ge e id fd tys ret)
    (arguments : ExactArgs ge e le m args tys values)
    (xi : ExternalCalls) fn k dst tr next :
    step1 xi ge (.State fn (callCode dst id tys ret args) k e le m) tr next ↔
    tr = E0 ∧ next = .Callstate fd values (.Kcall dst fn e le k) m := by
  obtain ⟨signature, visible, b, symbol, found⟩ := linked
  let ty := Ctypes.type.Tfunction tys ret cc_default
  have loc : ExactLocation ge e le m (.Evar id ty) b Ptrofs.zero .Full :=
    exact_global _ symbol visible
  have fnval := Aggregate.read_exact loc (.deref_loc_reference rfl)
  unfold callCode
  constructor
  · intro run
    cases run with
    | step_call _ _ _ _ _ _ _ _ _ _ _ _ _ _ classify eval actual lookup _ =>
      cases classify
      cases (fnval _).mp eval
      cases Option.some.inj (lookup.symm.trans found)
      rw [(arguments _).mp actual]
      exact ⟨rfl,rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl,rfl⟩
    exact .step_call _ _ _ _ _ _ _ _ _ _ _ _ _ _ rfl ((fnval _).mpr rfl)
      ((arguments _).mpr rfl) found signature

theorem call_entry (linked : Linked ge e id ef tys ret) (arguments : ExactArgs ge e le m args tys values)
    (xi : ExternalCalls) fn k dst tr next :
    step1 xi ge (.State fn (callCode dst id tys ret args) k e le m) tr next ↔
    tr = E0 ∧ next = .Callstate (.External ef tys ret cc_default) values (.Kcall dst fn e le k) m :=
  resolved_entry ⟨rfl,linked⟩ arguments xi fn k dst tr next

theorem call_external (run : ExactCall (external_call xi ef) (Genv.to_senv ge.genv_genv)
    values m out after) (tys : List Ctypes.type) (ret : Ctypes.type) k tr next :
    step1 xi ge (.Callstate (.External ef tys ret cc_default) values k m) tr next ↔
    tr = E0 ∧ next = .Returnstate out k after := by
  constructor
  · intro actual
    cases actual with
    | step_external_function _ _ _ _ _ _ _ _ _ _ h =>
      obtain ⟨rfl,rfl,rfl⟩ := (run _ _ _).mp h
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_external_function _ _ _ _ _ _ _ _ _ _ ((run _ _ _).mpr ⟨rfl,rfl,rfl⟩)


/-- Every history contains entry, the external transition and return.
The context can use the observed arguments and all three memories. -/
def callHistory (ef : external_function) : Evidence := fun _ start xs last =>
  ∃ tys ret values k out, xs =
    [(E0, .Callstate (.External ef tys ret cc_default) values k (memoryOf start)),
     (E0, .Returnstate out k (memoryOf last)), (E0,last)]

def callCosts (bytes : CellCost) := costs ⟨fun _ => 3⟩ bytes bytes

private theorem call_budget {s xs last size} {bytes : CellCost}
    (history : callHistory ef size s xs last)
    (extra : Extra (memoryOf s) (memoryOf last) (bytes.val size)) :
    Budget s xs last 3 (bytes.val size) (bytes.val size) := by
  obtain ⟨_,_,_,_,_,rfl⟩ := history
  refine ⟨Nat.le_refl _, ?_, extra⟩
  intro x hx
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
  rcases hx with rfl|rfl|rfl
  · exact fun ys unique all => Nat.le_trans (Extra.same _ ys unique all) (Nat.zero_le _)
  · exact extra
  · exact extra

theorem Executes.externalCall {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    [Supports (callHistory ef) extras ctx.store] {fn : function} {k : cont}
    {dst : Option ident} {size : Nat} {bytes : CellCost} {post : Post}
    (linked : Linked ge e id ef tys ret) (arguments : ExactArgs ge e le m args tys values)
    (run : ExactCall (external_call xi ef) (Genv.to_senv ge.genv_genv) values m out after)
    (space : Extra m after (bytes.val size))
    (finish : post E0 (set_opttemp dst out le) after) :
    Executes (required extras) (withExtras (callCosts bytes) ctx.store) size xi ge fn k e le m
      (callCode dst id tys ret args) post := by
  let start := state.State fn (callCode dst id tys ret args) k e le m
  let stop := state.State fn .Sskip k e (set_opttemp dst out le) after
  have progress : standard.Guarantees (callCosts bytes) size xi ge start
      (fun xs t => t = stop ∧ callHistory ef size start xs t) := by
    have enter := call_entry linked arguments xi fn k dst
    have effect := call_external run tys ret (.Kcall dst fn e le k)
    refine .step ⟨_, _, (enter _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr next actual
    obtain ⟨rfl,rfl⟩ := (enter _ _).mp actual
    refine .step ⟨_, _, (effect _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr next actual
    obtain ⟨rfl,rfl⟩ := (effect _ _).mp actual
    refine .step ⟨_, _, .step_returnstate _ _ _ _ _ _ _⟩ ?_
    intro tr next actual
    cases actual with
    | step_returnstate =>
      refine .done ⟨⟨rfl, ?_⟩, standard_iff.mpr (call_budget (ef := ef) ?_ space)⟩
      all_goals exact ⟨tys, ret, values, .Kcall dst fn e le k, out, rfl⟩
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) (callHistory ef) progress
    (fun _ _ h => h.2))
  rintro xs last ⟨⟨rfl, _, _, _, _, _, rfl⟩, costs⟩
  exact ⟨⟨_, _, rfl, finish⟩, costs⟩

end LeanC.Native.Resource
