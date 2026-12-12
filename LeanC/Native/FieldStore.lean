import LeanC.Native.FieldConstruction
import LeanC.Native.HeapAssignment
import LeanC.Native.ScalarStorage

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {d : ScalarDecl} {env : I → IntegerBindings} {value : I → d.Value}
    {rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64}
variable {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {field : FieldAccess base source path u' tag v ds (.plainRead d.kind)}

/-- The target can assign even if the previous contents are unknown.
The local binding and live writable range are the only memory premises. -/
def writable {kind : ScalarModel.ScalarKind}
    (a : FieldAccess base source path u' tag v ds (.plainRead kind))
    (ge : genv) (e : CompCert4Lean.Cfrontend.Clight.env) (m : mem) (b : block) : Prop :=
  ge.genv_cenv = a.lower.val.1 ∧
    PTree.get (tempId base.toNat) e = some (b,annotation (root u' tag v ds)) ∧
    ∃ off, coordinates a.lower.val.1 a.lower.val.2.2 = some (off,.Full) ∧
      Mem.valid_access m (scalarChunk kind) b (zOfInt off) .Writable

theorem writable_in {kind : ScalarModel.ScalarKind}
    (a : FieldAccess base source path u' tag v ds (.plainRead kind))
    {ge : genv} {e : CompCert4Lean.Cfrontend.Clight.env} {initial m : mem}
    (same : ge.genv_cenv = a.lower.val.1)
    (alloc : alloc_variables ge empty_env initial
      [(tempId base.toNat,annotation (root u' tag v ds))] e m) :
    a.writable ge e m initial.nextblock := by
  let vars := [(tempId base.toNat,annotation (root u' tag v ds))]
  have unique : (vars.map Prod.fst).Nodup := List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩
  obtain ⟨_,_,off,bf,live⟩ := a.lower.property.live same a.small alloc unique (n := 0) rfl
  have full : bf = .Full := (read_layout a.readable_field live.slice).2
  subst bf
  exact ⟨same,(allocated_local alloc unique (n := 0) rfl).1,
    off,by rw [← same]; exact live.measured,live.access a.readable_field .Writable⟩

theorem fresh_writable {kind : ScalarModel.ScalarKind}
    (a : FieldAccess base source path u' tag v ds (.plainRead kind)) (initial : mem) :
    ∃ e m, a.writable a.globals e m initial.nextblock := by
  let vars := [(tempId base.toNat,annotation (root u' tag v ds))]
  obtain ⟨e,m,alloc⟩ := allocate_frame a.globals empty_env initial vars
  exact ⟨e,m,a.writable_in rfl alloc⟩

theorem writable.unchanged {kind : ScalarModel.ScalarKind}
    {field : FieldAccess base source path u' tag v ds (.plainRead kind)}
    {ge e m b after} (dest : field.writable ge e m b)
    (kept : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    field.writable ge e after b := by
  obtain ⟨same,bound,off,coord,access⟩ := dest
  refine ⟨same,bound,off,coord,?_,access.2⟩
  intro byte within
  have perm := access.1 byte within
  have valid := Mem.perm_valid_block _ _ _ _ _ perm
  exact (kept.unchanged_on_perm _ _ _ _ valid valid).mp perm

/-- The same source offset determines the write, the frame condition
and the subsequent load. An overlapping union member is outside the
disjointness guarantee. -/
def storePost (a : FieldAccess base source path u' tag v ds (.plainRead d.kind))
    (x : d.Value) (b : block) (le : temp_env) (m : mem) : Post :=
  fun tr le' after =>
    let z := d.stored x
    tr = E0 ∧ le' = le ∧ ScalarResult d (d.observe x) (scalarDatum d.kind z) ∧
      a.observe z = some z ∧ ∃ off,
      FieldLayout.locate (FieldLayout.table (declarations u' tag ds))
        (root u' tag v ds) source = some (off,0) ∧
      Mem.store (scalarChunk d.kind) m b (zOfInt off) (scalarDatum d.kind z) = some after ∧
      Mem.unchanged_on (fun other byte => other ≠ b ∨
        ¬ InField a.lower.val.1 (typeof a.lower.val.2.2) off byte) m after ∧
      ∀ (ge : genv) (e : CompCert4Lean.Cfrontend.Clight.env),
        ge.genv_cenv = a.lower.val.1 →
        PTree.get (tempId base.toNat) e = some (b,annotation (root u' tag v ds)) →
        a.writable ge e after b ∧
        InitializedAt base.toNat (root u' tag v ds) a.lower.val.1 a.lower.val.2.2
          (.plainRead d.kind) z ge e after b off .Full ∧
        ∀ temps, ExactValue ge e temps after a.lower.val.2.2 (scalarDatum d.kind z)

private theorem outside {ty : Ctypes.type} {ce : composite_env}
    {kind : ScalarModel.ScalarKind} {b : block} {m after : mem} {x : val} {off : Int}
    (eq : ty = qualifiedScalar kind false)
    (stored : Mem.store (scalarChunk kind) m b (zOfInt off) x = some after) :
    Mem.unchanged_on (fun other byte => other ≠ b ∨ ¬ InField ce ty off byte) m after := by
  apply Mem.store_unchanged_on _ _ _ _ _ _ _ stored
  rintro byte ⟨lo,hi⟩ (ne|away)
  · exact ne rfl
  apply away
  change intOfZ (zOfInt off) ≤ intOfZ byte at lo
  change intOfZ byte < intOfZ (ZArith.BinInt.Z.add (zOfInt off)
    (CompCert4Lean.Common.Memdata.size_chunk (scalarChunk kind))) at hi
  rw [intOfZ_zOfInt] at lo
  rw [Layout.plus,intOfZ_zOfInt] at hi
  rw [InField,eq,(scalar_access ce kind).2.1]
  exact ⟨lo,hi⟩

/-- The assignment step only requires the actual expression, its evaluated
value and the conversion performed by Clight. The operand may have run
earlier code to produce that value in the current memory. -/
theorem write_step {ge e m b le} {arg : expr} {raw : val}
    (x : d.Value) (dest : field.writable ge e m b)
    (rep : ScalarResult d (d.observe x) (scalarDatum d.kind (d.stored x)))
    (eval : ExactValue ge e le m arg raw)
    (cast : Cop.sem_cast raw (typeof arg) (qualifiedScalar d.kind false) m =
      some (scalarDatum d.kind (d.stored x)))
    (ctx : ScopedDraft scope) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (n : Nat) (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls) fn k :
    Executes (required extras) (withExtras oneStepCosts ctx.store) n xi ge fn k e le m
      (.Sassign field.lower.val.2.2 arg) (field.storePost x b le m) := by
  obtain ⟨envEq,bound,off,coord,access⟩ := dest
  obtain ⟨_,_,slice,_,within,measured,loc⟩ := field.lower.property.exact ge envEq
  rw [envEq] at measured
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans measured))
  have unsigned := within.unsigned (envEq.symm ▸ field.small)
  have ty : typeof field.lower.val.2.2 = qualifiedScalar d.kind false :=
    field.lower.property.targetType.trans (read_layout field.readable_field slice).1
  have mode : access_mode (typeof field.lower.val.2.2) = .By_value (scalarChunk d.kind) := by
    rw [ty]; exact (scalar_access ge.genv_cenv d.kind).1
  have range := d.stored_range x
  have readback := field.plain_observe range
  rw [← ty] at cast
  obtain ⟨after,stored⟩ := Mem.valid_access_store _ _ _ _ (scalarDatum d.kind (d.stored x)) access
  have step := Heap.assign_step (loc bound le m) mode eval cast
    (by rw [unsigned]; exact stored) xi fn k (after := after)
  refine Executes.store (ctx := ctx) (extras := extras) stored step ?_ _
  refine ⟨rfl,rfl,rep,readback,off,field.located coord,stored,outside ty stored,?_⟩
  intro ge' e' same binding
  have load : Mem.load (scalarChunk d.kind) after b (zOfInt off) =
      some (scalarDatum d.kind (d.stored x)) := by
    rw [Mem.load_store_same _ _ _ _ _ _ stored,scalar_roundtrip range]
  refine ⟨⟨same,binding,off,coord,Mem.store_valid_access_1 _ _ _ _ _ _ stored _ _ _ _ access⟩,
    ⟨same,range,binding,coord,load⟩,?_⟩
  obtain ⟨_,_,slice',fits',_,whereAt,here⟩ := field.lower.property.exact ge' same
  rw [same] at whereAt
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans whereAt))
  obtain ⟨_,read,_,result⟩ := read_at slice' fits' unsigned (fun t => here binding t after)
    field.lower.property.targetType field.readable_field (raw := d.stored x) range load
  have src := readback
  rw [observe,field.located coord,Option.bind_some] at src
  cases Option.some.inj (src.symm.trans read)
  exact result

/-- A fresh or previously written member. The supplied operand already
contains any destination conversion, verified in the source domain. -/
def PreparedStore.assign (h : field.PreparedStore ctx rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (blocks : I → block) :
    Certified ctx extras source (write := storeRhs rhs.term.expr)
      (fun src code => PathCorrect base src path u' tag v ds field.lower.val.1 field.lower.val.2 ∧
        readable field.lower.val.2.1 = some (.plainRead d.kind) ∧
        FitsPointer field.lower.val.1 (annotation (root u' tag v ds)) ∧
        ∃ arg, ScalarExprCorrect d rhs.term.expr (fun i => (env i).inScope scope) value arg ∧
          code = .Sassign field.lower.val.2.2 arg) size
      (fun i _ ge e le m => IntegerMatches ((env i).inScope scope) le ∧ field.writable ge e m (blocks i))
      (fun i => field.storePost (value i) (blocks i)) := by
  let arg := certifyScalarExpr rhs.inScope
  refine ⟨h.resources.transfer rfl,.Sassign field.lower.val.2.2 arg.val,oneStepCosts,
    ⟨field.lower.property,field.readable_field,field.small,_,arg.property,rfl⟩,?_⟩
  rintro i xi ge fn k e le m ⟨ints,dest⟩
  obtain ⟨v',rep,eval⟩ := (arg.property.evaluate i).result
  cases scalar_stored rep
  have cast := scalar_cast d (d.stored_range (value i)) m
  rw [← arg.property.type_correct] at cast
  exact write_step (value i) dest rep (eval ints ge e m) cast ctx extras _ xi fn k

theorem PreparedStore.covered (h : field.PreparedStore ctx rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (initial : mem := Mem.empty) :
    (h.assign size extras (fun _ => initial.nextblock)).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨e,m,writable⟩ := field.fresh_writable initial
  exact ⟨Main.noProviders,field.globals,e,_,m,(env i).initialized scope,writable⟩

end LeanC.Native.Aggregate.FieldAccess
