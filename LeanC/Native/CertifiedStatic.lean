import LeanC.Native.StaticCertificate
import LeanC.Native.CertifiedExpression

namespace LeanC.Native.Resource
open LeanC.Native.Static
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
open CompCert4Lean.Common.Events (E0)

variable {scope : List Type} {α : Type} [IsCType α]

/-- Global bytes exist at entry and are counted separately from additional
bytes allocated while evaluating the expression. -/
def globalBytes (s : StaticLiteral) : Nat := (staticBytes s.element.kind s.values).toNat

theorem globalBytes_exact (s : StaticLiteral) :
    (globalBytes s : Int) = intOfZ (init_data_list_size (global s).gvar_init) := by
  change (globalBytes s : Int) = intOfZ (init_data_list_size (s.values.map (integerInit (literalKind s.form))))
  rw [init_size, kind, globalBytes, Int.toNat_of_nonneg]
  exact Int.mul_nonneg (Int.le_of_lt (element_layout (PTree.empty _) s.element.kind 0).positive)
    (Int.natCast_nonneg _)

def staticEntry (id : ident) (s : StaticLiteral) : Entry block :=
  fun b _ ge e _ m => Static.Initialized ge id s m b ∧ PTree.get id e = none

/-- Use the existing expression as the input. Its global declaration is
`Static.global lit.source` under the supplied identifier. -/
def certifyStaticIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (source : CExpr (ScopedDraft scope) α)
    (resources : CExpr.ResourceProof ctx source)
    (lit : CheckedStaticLiteral) (id dst : ident) (same : resolve source = some lit.source := by rfl) :
    Certified ctx extras source
      (fun src code => ∃ a, LiteralCorrect src id lit.source (global lit.source) a ∧ code = .Sset dst a)
      (fun _ : block => globalBytes lit.source) (staticEntry id lit.source)
      (fun b le m tr le' m' => tr = E0 ∧ m' = m ∧ le' = PTree.set dst (.Vptr b Ptrofs.zero) le) := by
  have cert := literal_correct source lit id same
  refine ⟨resources.transfer rfl, .Sset dst (place id lit.source), pureCosts, ⟨_,cert,rfl⟩, ?_⟩
  intro b xi ge fn k e le m pre
  have ptr := (cert.exact (le := le) pre.1 pre.2).2.1
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (value_resources ptr (globalBytes lit.source) xi fn dst k))
  exact fun _ _ h => ⟨⟨_, _, h.1.result, h.1.silent, rfl, rfl⟩, h.2⟩

/-- A constant-index read checks the original base, element type, declared
length and index. All execution and resource guarantees refer to the
same Clight statement and to the same initial global. -/
def certifyStaticIndexIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (source : CExpr (ScopedDraft scope) α)
    (resources : CExpr.ResourceProof ctx source)
    (lit : CheckedStaticLiteral) (i : Fin lit.source.count) (id dst : ident)
    (selected : Selects lit.source i source := by exact ⟨rfl,rfl,rfl,rfl⟩) :
    Certified ctx extras source
      (fun src code => ∃ a, IndexCorrect src id lit.source i (global lit.source) a ∧ code = .Sset dst a)
      (fun _ : block => globalBytes lit.source) (staticEntry id lit.source)
      (fun _ le m tr le' m' => tr = E0 ∧ m' = m ∧
        le' = PTree.set dst (intValue lit.source.element.kind (element lit.source i)) le ∧
        (PTree.get dst le').bind (observeInt lit.source.element.kind) = some (element lit.source i)) := by
  have cert := Static.index_correct source lit id i selected
  refine ⟨resources.transfer rfl, .Sset dst (indexCode id lit.source i), pureCosts, ⟨_,cert,rfl⟩, ?_⟩
  intro b xi ge fn k e le m pre
  have read := cert.exact (le := le) pre.1 pre.2
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (value_resources read (globalBytes lit.source) xi fn dst k))
  intro xs last h
  refine ⟨⟨_, _, h.1.result, h.1.silent, rfl, rfl, ?_⟩, h.2⟩
  erw [PTree.gss, Option.bind_some]
  exact observe_int cert.range

/-- Both constant and computed reads use the same initialized global
throughout a frame that leaves its symbol visible. -/
theorem static_frame {id : ident} {s : StaticLiteral} {prog : Clight.program} {m : mem}
    (installed : Installed prog id s) (init : Genv.init_mem (image prog) = some m)
    (vars : List (ident × Ctypes.type)) (unique : (vars.map Prod.fst).Nodup)
    (fresh : id ∉ vars.map Prod.fst) :
    let ge := Clight.globalenv prog
    ∃ e entered b after,
      alloc_variables ge empty_env m vars e entered ∧
      Mem.free_list entered (blocks_of_env ge e) = some after ∧
      Static.Initialized ge id s after b ∧ Static.Initialized ge id s entered b ∧
      PTree.get id e = none := by
  intro ge
  obtain ⟨b, ready⟩ := global_initialized installed init
  obtain ⟨e, entered, run⟩ := allocate_frame ge empty_env m vars
  obtain ⟨after, released⟩ := allocated_frame_releases run unique
  have live := ready.enter run
  exact ⟨e, entered, b, after, run, released, live.release released, live, unshadowed run fresh⟩

/-- From global initialization through an arbitrary fresh local frame.
The budget is for consuming the expression, and the same global contents
are available when the frame is released. -/
theorem static_index_in_frame (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (source : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) (i : Fin lit.source.count) (id dst : ident)
    (selected : Selects lit.source i source) {prog : Clight.program} {m : mem}
    (installed : Installed prog id lit.source) (init : Genv.init_mem (image prog) = some m)
    (vars : List (ident × Ctypes.type)) (unique : (vars.map Prod.fst).Nodup)
    (fresh : id ∉ vars.map Prod.fst) (resources : CExpr.ResourceProof ctx source) :
    let ge := Clight.globalenv prog
    let c := certifyStaticIndexIn ctx extras source resources lit i id dst selected
    ∃ e entered b after,
      alloc_variables ge empty_env m vars e entered ∧
      Mem.free_list entered (blocks_of_env ge e) = some after ∧
      Static.Initialized ge id lit.source after b ∧
      ∀ xi fn k le, let start := state.State fn c.code k e le entered
        Total xi ge start fun xs last =>
          last = .State fn .Sskip k e (PTree.set dst (intValue lit.source.element.kind
            (element lit.source i)) le) entered ∧ events xs = E0 ∧ Budget start xs last 1 0 0 ∧
          extras.Holds ctx.store (globalBytes lit.source) start xs last := by
  intro ge c
  obtain ⟨e, entered, b, after, run, released, kept, live, visible⟩ :=
    static_frame installed init vars unique fresh
  refine ⟨e, entered, b, after, run, released, kept, ?_⟩
  intro xi fn k le start
  apply (c.guarantees b xi ge fn k e le entered ⟨live, visible⟩).weaken
  intro xs last h
  obtain ⟨⟨le',m',lastEq,silent,memEq,out,_⟩, budget, extra⟩ := h
  exact ⟨by rw [lastEq, memEq, out], silent, budget, extra⟩

end LeanC.Native.Resource
