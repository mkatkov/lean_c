import LeanC.Native.PackedStore

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary hiding Z
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {raw value : I → Int} {k : IntKind} {w : Nat}
    {bindings : I → IntegerBindings} {d : IntegerDecl}
    {rhs : CheckedInteger (ScopedDraft scope) bindings d value}
    {field : FieldAccess base source path u' tag v ds (.sliceRead k w)}

/-- Recover the complete carrier at the source position in the actual
post-memory. The read needs no assumption about the updated bytes. -/
theorem initialized_after {ge e m b off bf le tr mid after} {prior x : Int}
    (init : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e m b off bf)
    (post : updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      k w x b le m tr mid after) :
    Mem.store (readChunk (.sliceRead k w)) m b (zOfInt off)
      (carrier (.sliceRead k w) (Packed.replace field.point.2 w prior x)) = some after ∧
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) (Packed.replace field.point.2 w prior x) ge e after b off bf := by
  obtain ⟨envEq,valid,bound,coord,load⟩ := init
  obtain ⟨_,_,_,_,same,written,_⟩ := post
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans same))
  obtain ⟨_,_,slice,_,fits,measured,_⟩ := field.lower.property.exact field.globals rfl
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans measured))
  have position := congrArg Prod.snd (Option.some.inj (field.point_eq.symm.trans (field.located coord)))
  change field.point.2 = positionOf bf at position
  have ok := field.admits valid
  rw [position] at ok ⊢
  have stored := written.exactStore ok (by rw [fits.unsigned field.small]; exact load)
  rw [fits.unsigned field.small] at stored
  have next := Packed.range ok x
  refine ⟨stored,envEq,next,bound,coord,?_⟩
  rw [Mem.load_store_same _ _ _ _ _ _ stored,
    carrier_roundtrip (read_layout field.readable_field slice).2 next]

variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {observed : I → Int}
    {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}

/-- The entry condition shared by the pure and call-based assignments. -/
abbrev Writable (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (prior : Int) (ge : genv) (e : env) (m : mem) (b : block) : Prop :=
  ∃ off bf, InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
    (.sliceRead k w) prior ge e m b off bf ∧
    Mem.valid_access m (readChunk (.sliceRead k w)) b (zOfInt off) .Writable

theorem SameCarrier.chunk (same : field.SameCarrier other) :
    readChunk (.sliceRead k w) = readChunk (.sliceRead j n) := by
  have size := same.size
  cases k <;> cases j <;> first | rfl | contradiction

/-- The two paths may have different bitfield descriptors. Derive the
second one from the declared layout and retain the actual loaded word. -/
theorem SameCarrier.writable (same : field.SameCarrier other)
    {z ge e m b} (ready : field.Writable z ge e m b) :
    other.Writable z ge e m b := by
  obtain ⟨off,bf,⟨ce,ok,binding,coord,loaded⟩,perm⟩ := ready
  have first := congrArg Prod.fst (Option.some.inj ((field.located coord).symm.trans field.point_eq))
  change off = field.point.1 at first
  have atOther : off = other.point.1 := first.trans same.offset
  obtain ⟨out,loc,_,_⟩ := other.atPosition other.point_eq
  rw [same.chunk,atOther] at loaded perm
  exact ⟨_,out,⟨ce,same.range ok,binding,loc,loaded⟩,perm⟩

/-- Identify the store and reestablish writable access, including the
same bytes outside the updated window. -/
theorem Writable.after {ge e m b le tr mid after} {prior x : Int}
    (ready : field.Writable prior ge e m b)
    (post : updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      k w x b le m tr mid after) :
    let word := Packed.replace field.point.2 w prior x
    Mem.store (readChunk (.sliceRead k w)) m b (zOfInt field.point.1)
      (carrier (.sliceRead k w) word) = some after ∧ field.Writable word ge e after b := by
  obtain ⟨off,bf,init,perm⟩ := ready
  have first := congrArg Prod.fst (Option.some.inj ((field.located init.2.2.2.1).symm.trans field.point_eq))
  change off = field.point.1 at first
  subst off
  obtain ⟨store,live⟩ := initialized_after (field := field) init post
  exact ⟨store,_,_,live,Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ perm⟩

/-- Only the caller block needs protection when releasing a callee frame. -/
theorem preserveCarrierOn {P : block → Z → Prop} {b off bf ge e m changed} {prior : Int}
    (ready : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e m b off bf)
    (writable : Mem.valid_access m (readChunk (.sliceRead k w)) b (zOfInt off) .Writable)
    (same : Mem.unchanged_on P m changed) (protectedBlock : ∀ byte, Mem.valid_block m b → P b byte) :
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e changed b off bf ∧
      Mem.valid_access changed (readChunk (.sliceRead k w)) b (zOfInt off) .Writable := by
  obtain ⟨layout,range,bound,coord,loaded⟩ := ready
  refine ⟨⟨layout,range,bound,coord,Mem.load_unchanged_on _ _ _ _ _ _ _ same ?_ loaded⟩,?_,writable.2⟩
  · exact fun byte within => protectedBlock byte (Mem.perm_valid_block _ _ _ _ _ (writable.1 byte within))
  · intro byte within
    have perm := writable.1 byte within
    have valid := Mem.perm_valid_block _ _ _ _ _ perm
    exact (same.unchanged_on_perm _ _ _ _ (protectedBlock byte valid) valid).mp perm

/-- A pure integer callee preserves the initialized carrier and the
permission required by the following read-modify-write. -/
theorem preserveCarrier {b off bf ge e m changed} {prior : Int}
    (ready : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e m b off bf)
    (writable : Mem.valid_access m (readChunk (.sliceRead k w)) b (zOfInt off) .Writable)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m changed) :
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e changed b off bf ∧
      Mem.valid_access changed (readChunk (.sliceRead k w)) b (zOfInt off) .Writable := by
  exact preserveCarrierOn (field := field) ready writable same (fun _ valid => valid)

theorem Writable.valid {ge e m b x} (ready : field.Writable x ge e m b) : Mem.valid_block m b := by
  obtain ⟨off,_,_,writable⟩ := ready
  apply Mem.perm_valid_block _ _ _ _ _ (writable.1 (zOfInt off) ?_)
  change intOfZ _ ≤ intOfZ _ ∧ intOfZ _ < intOfZ (ZArith.BinInt.Z.add _ _)
  rw [Layout.plus]
  exact ⟨Int.le_refl _,Int.lt_add_of_pos_right _ (CompCert4Lean.Common.Memdata.size_chunk_pos _)⟩

theorem Writable.unchangedOn {P : block → Z → Prop} {ge e m after b x}
    (ready : field.Writable x ge e m b) (same : Mem.unchanged_on P m after)
    (protectedBlock : ∀ byte, P b byte) :
    field.Writable x ge e after b := by
  obtain ⟨off,bf,init,perm⟩ := ready
  exact ⟨off,bf,preserveCarrierOn (field := field) init perm same (fun byte _ => protectedBlock byte)⟩

theorem Writable.unchanged {ge e m after b x}
    (ready : field.Writable x ge e m b)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    field.Writable x ge e after b := by
  obtain ⟨off,bf,init,perm⟩ := ready
  exact ⟨off,bf,preserveCarrier (field := field) init perm same⟩

/-- A write at the declared position changes the stored word but
preserves access through the same local field. -/
theorem Writable.stored {ge e m b x y changed}
    (ready : field.Writable x ge e m b)
    (range : rawRange (.sliceRead k w) y)
    (store : Mem.store (readChunk (.sliceRead k w)) m b (zOfInt field.point.1)
      (carrier (.sliceRead k w) y) = some changed) :
    field.Writable y ge e changed b := by
  obtain ⟨off,_,⟨ce,_,bound,coord,_⟩,perm⟩ := ready
  have eq := congrArg Prod.fst (Option.some.inj ((field.located coord).symm.trans field.point_eq))
  change off = field.point.1 at eq
  subst off
  obtain ⟨bits,coords,slice,_⟩ := field.atPosition field.point_eq
  refine ⟨_,bits,⟨ce,range,bound,coords,?_⟩,Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ perm⟩
  exact (Mem.load_store_same _ _ _ _ _ _ store).trans (congrArg some
    (carrier_roundtrip (read_layout field.readable_field slice).2 range))

open CompCert4Lean.Common.Memdata (size_chunk)

theorem carrierBytes (k : IntKind) (w : Nat) :
    intOfZ (size_chunk (readChunk (.sliceRead k w))) = scalarObjectBytes (.scalarInt k) := by
  cases k <;> rfl

/-- Both fields live in the same block. Separation of the actual
carrier byte ranges preserves all the bytes of the other load. -/
theorem Separate.preserved (apart : field.Separate other) {ge e m after b old v'}
    (ready : other.Writable old ge e m b)
    (store : Mem.store (readChunk (.sliceRead k w)) m b (zOfInt field.point.1) v' = some after) :
    other.Writable old ge e after b := by
  obtain ⟨off,bf,⟨ce,ok,bind,coord,load⟩,perm⟩ := ready
  have loc := congrArg Prod.fst (Option.some.inj ((other.located coord).symm.trans other.point_eq))
  change off = other.point.1 at loc
  subst off
  refine ⟨_,_,⟨ce,ok,bind,coord,?_⟩,Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ perm⟩
  refine (Mem.load_store_other _ _ _ _ _ _ store _ _ _ ?_).trans load
  apply Or.inr
  change intOfZ (ZArith.BinInt.Z.add (zOfInt other.point.1) (size_chunk (readChunk (.sliceRead j n)))) ≤
      intOfZ (zOfInt field.point.1) ∨
    intOfZ (ZArith.BinInt.Z.add (zOfInt field.point.1) (size_chunk (readChunk (.sliceRead k w)))) ≤
      intOfZ (zOfInt other.point.1)
  rw [Layout.plus,Layout.plus,intOfZ_zOfInt,intOfZ_zOfInt,carrierBytes,carrierBytes]
  exact apart.symm

/-- The second operation needs access to its full carrier, but only
bytes outside the first store need values on entry. -/
def Outside (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (z : Int) (m : mem) (b : block) : Prop :=
  Mem.valid_access m (readChunk (.sliceRead j n)) b (zOfInt other.point.1) .Writable ∧
  ∀ t : Nat, (t : Int) < scalarObjectBytes (.scalarInt j) →
    ¬field.ContainsByte (other.point.1 + t) →
    Packed.ByteAt m b (other.point.1 + t) (Packed.byteAt z t)

theorem Outside.unchanged {z m after b} (ready : field.Outside other z m b)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after) :
    field.Outside other z after b := by
  have valid : Mem.valid_block m b := by
    apply Mem.perm_valid_block _ _ _ _ _ (ready.1.1 (zOfInt other.point.1) ?_)
    have pos : 0 < scalarObjectBytes (.scalarInt j) := by cases j <;> decide
    refine ⟨Int.le_refl _,?_⟩
    change intOfZ (zOfInt other.point.1) < intOfZ
      (ZArith.BinInt.Z.add (zOfInt other.point.1) (size_chunk (readChunk (.sliceRead j n))))
    rw [Layout.plus,carrierBytes]
    omega
  refine ⟨⟨?_,ready.1.2⟩,fun t lt outside =>
    Mem.loadbytes_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => valid) (ready.2 t lt outside)⟩
  intro byte within
  exact (same.unchanged_on_perm _ _ _ _ valid valid).mp (ready.1.1 byte within)

theorem outside_store {addr : Int} (out : ¬field.ContainsByte addr) {m after b v' x}
    (put : Mem.store (readChunk (.sliceRead k w)) m b (zOfInt field.point.1) v' = some after)
    (before : Packed.ByteAt m b addr x) : Packed.ByteAt after b addr x := by
  refine (Mem.loadbytes_store_other _ _ _ _ _ _ put _ _ _ ?_).trans before
  apply Or.inr
  apply Or.inr
  change intOfZ (ZArith.BinInt.Z.add (zOfInt addr) (zOfInt 1)) ≤ intOfZ (zOfInt field.point.1) ∨
    intOfZ (ZArith.BinInt.Z.add (zOfInt field.point.1) (size_chunk (readChunk (.sliceRead k w)))) ≤
      intOfZ (zOfInt addr)
  rw [Layout.plus,Layout.plus,intOfZ_zOfInt,intOfZ_zOfInt,intOfZ_zOfInt,carrierBytes]
  unfold ContainsByte at out
  omega

/-- No additional value is required for an identical unit. -/
def Prior (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (z : Int) (ge : genv) (e : env) (m : mem) (b : block) : Prop :=
  (field.Separate other → other.Writable z ge e m b) ∧
  (field.Overlap other → field.Outside other z m b)

variable {current : I → Int}

/-- Construct both loads from one allocation. The disjoint case
initializes a second unit without disturbing the first one. -/
theorem CarrierAfter.initialize (h : field.CarrierAfter other value current)
    (i : I) {ge : genv} {e : env} {initial m : mem}
    (envEq : ge.genv_cenv = field.lower.val.1)
    (alloc : alloc_variables ge empty_env initial
      [(tempId base.toNat,annotation (root u' tag v ds))] e m)
    {old : Int} (ok : rawRange (.sliceRead k w) old) :
    ∃ after, field.Writable old ge e after initial.nextblock ∧
      field.Prior other (current i) ge e after initial.nextblock := by
  obtain ⟨off,bf,mid,_,write,init,perm⟩ :=
    initialize_writable_field field.lower.property field.small field.readable_field envEq alloc
      (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl ok
  have first : field.Writable old ge e mid initial.nextblock := ⟨off,bf,init,perm⟩
  cases h with
  | same eq =>
    exact ⟨mid,first,fun apart => (eq.not_separate apart).elim,fun mix => (mix.1 eq).elim⟩
  | separate apart known =>
    obtain ⟨_,_,pos,bits,live⟩ := other.lower.property.live envEq other.small alloc
      (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl
    obtain ⟨after,put,next,loaded⟩ :=
      (live.after_store write).initialize other.readable_field (known i)
    have atOther := live.measured
    rw [envEq] at atOther
    have loc := congrArg Prod.fst (Option.some.inj ((other.located atOther).symm.trans other.point_eq))
    change pos = other.point.1 at loc
    subst pos
    exact ⟨after,apart.symm.preserved first put,
      fun _ => ⟨_,bits,⟨envEq,known i,init.2.2.1,atOther,loaded⟩,next.access other.readable_field .Writable⟩,
      fun mix => (mix.2 apart).elim⟩
  | overlap mix rest =>
    -- Initialize the second unit first. Putting back the first unit
    -- leaves exactly the outside bytes required by the specification.
    have range := merge_range (field := field) (other := other) (value i) (rest i)
    obtain ⟨pos,_,prepared,measured,put,_,access⟩ :=
      initialize_writable_field other.lower.property other.small other.readable_field envEq alloc
        (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl range
    have loc := congrArg Prod.fst (Option.some.inj ((other.located measured).symm.trans other.point_eq))
    change pos = other.point.1 at loc
    subst pos
    have atFirst := congrArg Prod.fst (Option.some.inj
      ((field.located init.2.2.2.1).symm.trans field.point_eq))
    change off = field.point.1 at atFirst
    subst off
    have valid := Mem.store_valid_access_1 _ _ _ _ _ _ put _ _ _ _
      (Mem.store_valid_access_3 _ _ _ _ _ _ write)
    obtain ⟨after,wrote⟩ := Mem.valid_access_store _ _ _ _ (carrier (.sliceRead k w) old) valid
    obtain ⟨bits,coord,slice,_⟩ := field.atPosition field.point_eq
    refine ⟨after,⟨_,bits,⟨envEq,ok,init.2.2.1,coord,?_⟩,
      Mem.store_valid_access_1 _ _ _ _ _ _ wrote _ _ _ _ valid⟩,
      fun apart => (mix.2 apart).elim, fun _ => ⟨Mem.store_valid_access_1 _ _ _ _ _ _ wrote _ _ _ _ access,
        fun t lt outside => outside_store outside wrote (Packed.store_bytes (other.admits range).1 range put t lt)⟩⟩
    exact (Mem.load_store_same _ _ _ _ _ _ wrote).trans
      (congrArg some (carrier_roundtrip (read_layout field.readable_field slice).2 ok))

open CompCert4Lean.Common.Events (E0)

variable {extras : Rules ctx.rs} {size : I → Nat}
    {left : Option (StoreRhs scope)}
    {origin : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {first : Certified ctx extras source origin size pre post left}
    {blocks : I → block}

theorem Writable.loaded {ge e m b z} (ready : field.Writable z ge e m b) :
    Mem.load (readChunk (.sliceRead k w)) m b (zOfInt field.point.1) =
      some (carrier (.sliceRead k w) z) := by
  obtain ⟨off,_,init,_⟩ := ready
  have eq := congrArg Prod.fst (Option.some.inj ((field.located init.2.2.2.1).symm.trans field.point_eq))
  rw [← show off = field.point.1 from eq]
  exact init.2.2.2.2

/-- At a fixed state there is only one possible initial carrier,
including for signed declarations with an unsigned stored word. -/
theorem Writable.unique {ge e m b x y} (a : field.Writable x ge e m b)
    (c : field.Writable y ge e m b) : x = y := by
  have eq : val.Vint (word x) = val.Vint (word y) :=
    Option.some.inj (a.loaded.symm.trans c.loaded)
  have bits := congrArg (fun z => z.val) (val.Vint.inj eq)
  obtain ⟨_,_,⟨_,ok,_,_,_⟩,_⟩ := a
  obtain ⟨_,_,⟨_,valid,_,_,_⟩,_⟩ := c
  have widthOk := (field.admits ok).1
  have size : span k ≤ 4294967296 := by cases k <;> first | decide | contradiction
  rw [word_bits,word_bits,Int.emod_eq_of_lt ok.1 (Int.lt_of_lt_of_le ok.2 size),
    Int.emod_eq_of_lt valid.1 (Int.lt_of_lt_of_le valid.2 size)] at bits
  exact (Int.toNat_of_nonneg ok.1).symm.trans
    ((congrArg Int.ofNat bits).trans (Int.toNat_of_nonneg valid.1))

/-- A second access cannot choose an easier argument by selecting
another source witness for the same initial memory and write. -/
theorem CarrierAfter.unique {written candidate : I → Int} {ge e m b} {i : I}
    (a : field.CarrierAfter other value current)
    (c : field.CarrierAfter other written candidate)
    (eq : value i = written i)
    (left : field.Prior other (current i) ge e m b)
    (right : field.Prior other (candidate i) ge e m b) :
    current i = candidate i := by
  cases a with
  | same same => rw [c.shared same]; exact eq
  | separate apart _ => exact (left.1 apart).unique (right.1 apart)
  | overlap mix rest =>
    cases c with
    | same h => exact (mix.1 h).elim
    | separate apart _ => exact (mix.2 apart).elim
    | overlap _ rest' =>
      apply Packed.bytes_ext (merge_range _ _) (merge_range _ _)
      intro t lt
      by_cases inside : field.ContainsByte (other.point.1 + t)
      · rw [merge_byte _ _ _ lt,merge_byte _ _ _ lt,ite_eq_left inside,ite_eq_left inside,eq]
      · exact ((left.2 mix).2 t lt inside).unique ((right.2 mix).2 t lt inside)

def Updated (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw value : I → Int) (bindings : I → IntegerBindings) (blocks : I → block)
    (i : I) (ge : genv) (e : env) (m : mem) : Post := fun tr mid changed =>
  tr = E0 ∧ IntegerMatches ((bindings i).inScope scope) mid ∧
  (∃ prepared, Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
    Mem.store (readChunk (.sliceRead k w)) prepared (blocks i) (zOfInt field.point.1)
      (carrier (.sliceRead k w) (field.updated raw value i)) = some changed) ∧
  field.Writable (field.updated raw value i) ge e changed (blocks i)

/-- The carrier relation depends on the store and its surrounding
memory, independently of the expression that performed the store. -/
theorem CarrierAfter.afterStore (h : field.CarrierAfter other (field.updated raw value) current)
    {i : I} {ge e m b changed}
    (prior : field.Prior other (current i) ge e m b)
    (preparedStore : ∃ prepared, Mem.unchanged_on (fun p _ => Mem.valid_block m p) m prepared ∧
      Mem.store (readChunk (.sliceRead k w)) prepared b (zOfInt field.point.1)
        (carrier (.sliceRead k w) (field.updated raw value i)) = some changed)
    (live : field.Writable (field.updated raw value i) ge e changed b) :
    other.Writable (current i) ge e changed b := by
  cases h with
  | same eq => exact eq.writable live
  | separate apart _ =>
    obtain ⟨prepared,unchanged,store⟩ := preparedStore
    exact apart.preserved ((prior.1 apart).unchanged unchanged) store
  | overlap mix rest =>
    obtain ⟨prepared,untouched,store⟩ := preparedStore
    have old := (prior.2 mix).unchanged untouched
    have access := Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ old.1
    obtain ⟨_,_,init,_⟩ := live
    have range := merge_range (field := field) (other := other) (field.updated raw value i) (rest i)
    obtain ⟨bits,coords,slice,_⟩ := other.atPosition other.point_eq
    refine ⟨_,bits,⟨init.1,range,init.2.2.1,coords,
      Packed.load_bytes (other.admits range).1 range (read_layout other.readable_field slice).2 access ?_⟩,access⟩
    intro t lt
    by_cases hit : field.ContainsByte (other.point.1 + t)
    · rw [merge_byte _ _ _ lt,ite_eq_left hit]
      have known := init.2.1
      have read := Packed.store_bytes (field.admits known).1 known store
        (other.point.1 + t - field.point.1).toNat (by unfold ContainsByte at hit; omega)
      rw [show field.point.1 + ((other.point.1 + t - field.point.1).toNat : Int) = other.point.1 + t by
        unfold ContainsByte at hit; omega] at read
      exact read
    · exact outside_store hit store (old.2 t lt hit)

/-- The same source case split accounts for both a plain operand
and a call frame preceding the store. -/
theorem CarrierAfter.writable (h : field.CarrierAfter other (field.updated raw value) current)
    {i : I} {ge e m tr mid changed}
    (prior : field.Prior other (current i) ge e m (blocks i))
    (out : field.Updated raw value bindings blocks i ge e m tr mid changed) :
    other.Writable (current i) ge e changed (blocks i) := by
  exact h.afterStore prior out.2.2.1 out.2.2.2

/-- The store may occur inside a callee. Entry and release preserve
the caller block, so the second view survives either side of the store. -/
theorem CarrierAfter.afterCall (h : field.CarrierAfter other (field.updated raw value) current)
    {i : I} {ge e m b entered changed final}
    (ready : field.Writable (raw i) ge e m b)
    (prior : field.Prior other (current i) ge e m b)
    (entry : Mem.unchanged_on (fun p _ => Mem.valid_block m p) m entered)
    (stored : Mem.store (readChunk (.sliceRead k w)) entered b (zOfInt field.point.1)
      (carrier (.sliceRead k w) (field.updated raw value i)) = some changed)
    (release : Mem.unchanged_on (fun p _ => Mem.valid_block m p) changed final) :
    field.Writable (field.updated raw value i) ge e final b ∧
      other.Writable (current i) ge e final b := by
  have init : rawRange (.sliceRead k w) (raw i) := by
    obtain ⟨_,_,live,_⟩ := ready
    exact live.2.1
  have written := Writable.stored (field := field) (Writable.unchanged ready entry)
    (Packed.range (field.admits init) (value i)) stored
  have read := h.afterStore prior ⟨_,entry,stored⟩ written
  have live := Writable.valid ready
  exact ⟨Writable.unchangedOn written release (fun _ => live),
    Writable.unchangedOn read release (fun _ => live)⟩

/-- Strengthen only the entry requirement. The first assignment and
its costs remain those of the original certificate. -/
def CarrierAfter.start (_h : field.CarrierAfter other (field.updated raw value) current)
    (first : Certified ctx extras source origin size pre post left) (blocks : I → block) :=
  first.withEntry (fun i _ ge e _ m => field.Prior other (current i) ge e m (blocks i))

/-- A consequence of the existing assignment certificate. The first
operand can have its own call frame. The store itself must be at the
source position and must leave the updated bytes writable. -/
structure Updates (field : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw value : I → Int) (bindings : I → IntegerBindings) (blocks : I → block)
    (first : Certified ctx extras source origin size pre post left) : Prop where
  coveredAt : ∀ {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}
    {current : I → Int} (use : field.CarrierAfter other (field.updated raw value) current),
    (use.start first blocks).Covered
  initialized : ∀ i, rawRange (.sliceRead k w) (raw i)
  before : ∀ i xi ge e le m, pre i xi ge e le m → field.Writable (raw i) ge e m (blocks i)
  advance : ∀ i xi ge e le m, pre i xi ge e le m →
    ∀ tr mid changed, post i le m tr mid changed →
      field.Updated raw value bindings blocks i ge e m tr mid changed

theorem PreparedUpdate.updates (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (initial : mem := Mem.empty) :
    field.Updates raw value bindings (fun _ => initial.nextblock)
      (h.assign size extras (fun _ => initial.nextblock)) := by
  refine ⟨?_,h.initialized,fun _ _ _ _ _ _ ready => ready.2,?_⟩
  · intro _ _ _ _ _ _ _ _ use
    refine ⟨h.domain,fun i => ?_⟩
    obtain ⟨e,m,alloc⟩ := allocate_frame field.globals empty_env initial
      [(tempId base.toNat,annotation (root u' tag v ds))]
    obtain ⟨after,init,prior⟩ := use.initialize i rfl alloc (h.initialized i)
    exact ⟨Main.noProviders,_,e,_,after,⟨(bindings i).initialized scope,init⟩,prior⟩
  · rintro i xi ge e le m ⟨temps,ready⟩ tr mid changed ⟨put,_⟩
    obtain ⟨store,live⟩ := Writable.after (field := field) ready put
    exact ⟨put.1,put.2.1.symm ▸ temps,⟨m,Mem.unchanged_on_refl _ _,store⟩,live⟩

namespace Updates

variable (h : field.Updates raw value bindings blocks first)

theorem covered (h : field.Updates raw value bindings blocks first) : first.Covered := by
  have cov := h.coveredAt (.same (field.sameCarrier field rfl rfl))
  refine ⟨cov.domain,fun i => ?_⟩
  obtain ⟨xi,ge,e,le,m,ready,_⟩ := cov.initialized i
  exact ⟨xi,ge,e,le,m,ready⟩

variable [SupportsPure extras ctx.store]

/-- The read uses the second declaration and its word after the store.
The client can ask for a specific observation using a source proof. -/
def readAs (use : field.CarrierAfter other (field.updated raw value) current)
    (checked : CExpr.SequenceProof ctx source left next none)
    (result : other.PreparedRead ctx current observed)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked (use.start first blocks) (result.assign size extras) (h.coveredAt use)
    (by
      intro i xi ge e le m ready tr mid changed out
      have updated := h.advance i xi ge e le m ready.1 tr mid changed out
      obtain ⟨off,bf,init,_⟩ := use.writable ready.2 updated
      exact ⟨_,off,bf,init⟩)
    tick keeps

def read (use : field.CarrierAfter other (field.updated raw value) current)
    (checked : CExpr.SequenceProof ctx source left next none)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  h.readAs use checked (use.read h.covered.domain h.initialized checked.second) tick keeps

variable {decl : IntegerDecl} {z : I → Int} [Supports storeHistory extras ctx.store]

/-- Derive the second store from the selected word in post-memory.
Coverage supplies any separate initialization in the same block. -/
def write (use : field.CarrierAfter other (field.updated raw value) current)
    (arg : CheckedInteger (ScopedDraft scope) bindings decl z)
    (checked : CExpr.SequenceProof ctx source left next (storeRhs arg.term.expr))
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  let after := use.write (ctx := ctx) h.covered.domain h.initialized arg checked.second
  Certified.sequence checked (use.start first blocks) (after.assign size extras blocks) (h.coveredAt use)
    (by
      intro i xi ge e le m ready tr mid changed out
      have updated := h.advance i xi ge e le m ready.1 tr mid changed out
      exact ⟨updated.2.1,use.writable ready.2 updated⟩)
    tick keeps

/-- A second assignment or read takes one transition, plus the two
transitions for sequencing. Retain the actual resource store, including
extensions, from the generic sequence proof. -/
def followingCosts (first : Certified ctx extras source origin size pre post left) :=
  withExtras (sequenceCost standard oneStepCosts (withExtras first.bounds .nil) oneStepCosts) ctx.store

omit [SupportsPure extras ctx.store] in
theorem write_result (use : field.CarrierAfter other (field.updated raw value) current)
    (arg : CheckedInteger (ScopedDraft scope) bindings decl z)
    (checked : CExpr.SequenceProof ctx source left next (storeRhs arg.term.expr))
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let intermediate := field.updated raw value
    let final := other.updated current z
    ∀ i xi ge fn c e le m, (use.start first blocks).entry i xi ge e le m →
      Executes (required extras) (followingCosts first) (size i) xi ge fn c e le m
        (h.write use arg checked tick keeps).val (fun tr output after =>
          tr = E0 ∧ IntegerMatches ((bindings i).inScope scope) output ∧
          (∃ prepared changed,
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk (.sliceRead k w)) prepared (blocks i) (zOfInt field.point.1)
              (carrier (.sliceRead k w) (intermediate i)) = some changed ∧
            Mem.store (readChunk (.sliceRead j n)) changed (blocks i) (zOfInt other.point.1)
              (carrier (.sliceRead j n) (final i)) = some after) ∧
          other.Writable (final i) ge e after (blocks i) ∧
          (field.Separate other → field.Writable (intermediate i) ge e after (blocks i))) := by
  intro intermediate final i xi ge fn c e le m ready
  apply Total.weaken ((h.write use arg checked tick keeps).property.2.2.2.2.2 i xi ge fn c e le m ready)
  rintro xs last ⟨⟨output,after,done,t,u,mid,changed,tr,firstOut,put,_⟩,cost⟩
  have updated := h.advance i xi ge e le m ready.1 t mid changed firstOut
  obtain ⟨stored,finalLive⟩ := (use.writable ready.2 updated).after put
  obtain ⟨rfl,temps,⟨prepared,untouched,written⟩,live⟩ := updated
  rw [put.1] at tr
  exact ⟨⟨output,after,done,tr,put.2.1.symm ▸ temps,
    ⟨prepared,changed,untouched,written,stored⟩,finalLive,fun apart => apart.symm.preserved live stored⟩,cost⟩

omit [Supports storeHistory extras ctx.store] in
theorem read_result (use : field.CarrierAfter other (field.updated raw value) current)
    (checked : CExpr.SequenceProof ctx source left next none)
    (result : other.PreparedRead ctx current observed)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    ∀ i xi ge fn c e le m, (use.start first blocks).entry i xi ge e le m →
      Executes (required extras) (followingCosts first) (size i) xi ge fn c e le m
        (h.readAs use checked result tick keeps).val (fun tr output after =>
          tr = E0 ∧
          (∃ prepared, Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk (.sliceRead k w)) prepared (blocks i) (zOfInt field.point.1)
              (carrier (.sliceRead k w) (field.updated raw value i)) = some after) ∧
          field.Writable (field.updated raw value i) ge e after (blocks i) ∧
          other.Writable (current i) ge e after (blocks i) ∧
          (CompCert4Lean.Lib.Maps.PTree.get (tempId scope.length) output).bind
            (readBack (resultOfRead (.sliceRead j n))) = some (observed i)) := by
  intro i xi ge fn c e le m ready
  apply Total.weaken ((h.readAs use checked result tick keeps).property.2.2.2.2.2 i xi ge fn c e le m ready)
  rintro xs last ⟨⟨output,after,done,t,u,mid,changed,tr,firstOut,rfl,rfl,_,_,_,back⟩,cost⟩
  have updated := h.advance i xi ge e le m ready.1 t mid after firstOut
  have atRead := use.writable ready.2 updated
  obtain ⟨rfl,_,store,live⟩ := updated
  exact ⟨⟨_,_,done,tr,store,live,atRead,back⟩,cost⟩

end Updates

def PreparedUpdate.storeReload (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    [SupportsPure extras ctx.store] (checked : h.resources.ThenRead)
    (initial : mem := Mem.empty)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  (h.updates size extras initial).readAs (.same (field.sameCarrier field rfl rfl)) checked
    (h.reload checked.second) tick keeps

end LeanC.Native.Aggregate.FieldAccess
