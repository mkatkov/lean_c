import LeanC.Native.FrameLayout

namespace LeanC.Native
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open LeanC.Clight LeanC.Clight.ObjectModel

def ExactLocation (ge : genv) (e : env) (le : temp_env) (m : mem) (place : expr)
    (b : block) (ofs : ptrofs) (bf : Ctypes.bitfield) : Prop :=
  ∀ loc offset field, eval_lvalue ge e le m place loc offset field ↔ loc = b ∧ offset = ofs ∧ field = bf

def localPlace (id : ident) (ty : Ctypes.type) := expr.Evar id ty
def addressOf (place : expr) := expr.Eaddrof place (.Tpointer (typeof place) Ctypes.noattr)

theorem exact_local (ge : genv) (e : env) (le : temp_env) (m : mem)
    {id : ident} {ty : Ctypes.type} {b : block} (found : PTree.get id e = some (b,ty)) :
    ExactLocation ge e le m (localPlace id ty) b Ptrofs.zero .Full := by
  intro loc ofs bf
  constructor
  · intro h
    cases h with
    | eval_Evar_local _ _ _ slot =>
      have eq := (Prod.mk.inj (Option.some.inj (slot.symm.trans found))).1
      exact ⟨eq, rfl, rfl⟩
    | eval_Evar_global _ _ _ none _ => cases (none.symm.trans found)
  · rintro ⟨rfl, rfl, rfl⟩
    exact .eval_Evar_local _ _ _ found

theorem exact_global {ge : genv} {e : env} {le : temp_env} {m : mem}
    {id : ident} {b : block} (ty : Ctypes.type)
    (sym : Genv.find_symbol ge.genv_genv id = some b) (fresh : PTree.get id e = none) :
    ExactLocation ge e le m (.Evar id ty) b Ptrofs.zero .Full := by
  intro loc off bf
  constructor
  · intro ev
    cases ev with
    | eval_Evar_local _ _ _ binding => cases fresh.symm.trans binding
    | eval_Evar_global _ _ _ _ found => exact ⟨Option.some.inj (found.symm.trans sym), rfl, rfl⟩
  · rintro ⟨rfl,rfl,rfl⟩
    exact .eval_Evar_global _ _ _ fresh sym

theorem ExactLocation.address {ge : genv} {e : env} {le : temp_env} {m : mem}
    {place : expr} {b : block} {ofs : ptrofs} (h : ExactLocation ge e le m place b ofs .Full) :
    ExactValue ge e le m (addressOf place) (.Vptr b ofs) := by
  intro v
  constructor
  · intro run
    cases run with
    | eval_Eaddrof _ _ _ _ place =>
      obtain ⟨rfl, rfl, _⟩ := (h _ _ _).mp place
      rfl
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro rfl
    exact .eval_Eaddrof _ _ _ _ ((h _ _ _).mpr ⟨rfl, rfl, rfl⟩)

variable {Γ : Type u} [CContext Γ] {frame : ObjectFrame Γ} {d : ScalarDecl}

def addressBlock (r : LocalObjectRef frame d) (initial : mem) : block :=
  frameBlock initial.nextblock (Frame.ordinal frame.slots r.slot)

theorem distinct_locals {d' : ScalarDecl} (left : LocalObjectRef frame d)
    (right : LocalObjectRef frame d') (different : left.slot ≠ right.slot) (initial : mem) :
    addressBlock left initial ≠ addressBlock right initial := by
  intro eq
  have idx := frameBlock_injective eq
  have x := Frame.local_nth frame.slots 0 left.declared
  have y := Frame.local_nth frame.slots 0 right.declared
  rw [idx, y] at x
  have slots := tempId_injective (Prod.mk.inj (Option.some.inj x)).1
  exact different (Nat.add_left_cancel slots.symm)

theorem local_binding (r : LocalObjectRef frame d) {ge : genv} {e₀ e : env} {initial m : mem}
    (run : alloc_variables ge e₀ initial (Frame.locals frame.slots) e m) :
    PTree.get (tempId r.slot) e = some (addressBlock r initial, scalarExprType d) ∧
    Mem.valid_block m (addressBlock r initial) ∧
    ObjectExtent m (addressBlock r initial) (scalarObjectBytes d.kind) := by
  have nth := Frame.local_nth frame.slots 0 r.declared
  rw [Nat.zero_add] at nth
  have item := allocated_local run (Frame.names_unique _ _ _) nth
  rw [← (scalar_layout ge.genv_cenv d).1]
  exact item

/-- The client supplies its original lvalue and address. Clight allocates
the local in declaration order, skipping temporaries. Storage is live
immediately after allocation and loses all permissions on frame exit. -/
structure LocalAddressCorrect (frame : ObjectFrame Γ) (d : ScalarDecl) (slot : Nat)
    (source : CExpr Γ d.type) (pointer : CExpr Γ (CPointerType d.type)) (place addr : expr) : Prop where
  original : ∃ r : LocalObjectRef frame d, r.slot = slot ∧ r.lvalue = source ∧ r.address = pointer ∧
    place = localPlace (tempId slot) (scalarExprType d) ∧ addr = addressOf place
  types : typeof place = scalarExprType d ∧ typeof addr = .Tpointer (scalarExprType d) Ctypes.noattr
  layout : ∀ ce, intOfZ (Ctypes.sizeof ce (typeof place)) = scalarObjectBytes d.kind ∧
    intOfZ (Ctypes.alignof ce (typeof place)) = scalarObjectBytes d.kind ∧
    0 < scalarObjectBytes d.kind ∧ Ctypes.complete_type ce (typeof place) = true
  allocate : ∀ ge initial, ∃ e m, alloc_variables ge empty_env initial (Frame.locals frame.slots) e m
  live : ∀ {ge e₀ initial e m}, alloc_variables ge e₀ initial (Frame.locals frame.slots) e m →
    let b := frameBlock initial.nextblock (Frame.ordinal frame.slots slot)
    PTree.get (tempId slot) e = some (b, scalarExprType d) ∧
    ¬ Mem.valid_block initial b ∧ Mem.valid_block m b ∧ ObjectExtent m b (scalarObjectBytes d.kind) ∧
    ∀ le, ExactLocation ge e le m place b Ptrofs.zero .Full ∧ ExactValue ge e le m addr (.Vptr b Ptrofs.zero)
  release : ∀ {ge initial e m}, alloc_variables ge empty_env initial (Frame.locals frame.slots) e m →
    ∃ after, Mem.free_list m (blocks_of_env ge e) = some after
  revoked : ∀ {ge initial e m before after}, alloc_variables ge empty_env initial (Frame.locals frame.slots) e m →
    Mem.free_list before (blocks_of_env ge e) = some after →
    ∀ ofs k p, 0 ≤ intOfZ ofs ∧ intOfZ ofs < scalarObjectBytes d.kind →
      ¬Mem.perm after (frameBlock initial.nextblock (Frame.ordinal frame.slots slot)) ofs k p

def certifyLocalAddress (r : LocalObjectRef frame d) :
    { code : expr × expr // LocalAddressCorrect frame d r.slot r.lvalue r.address code.1 code.2 } := by
  let place := localPlace (tempId r.slot) (scalarExprType d)
  refine ⟨(place,addressOf place), ⟨r, rfl, rfl, rfl, rfl, rfl⟩, ⟨rfl, rfl⟩,
    fun ce => scalar_layout ce d, fun ge m => allocate_frame ge _ m _, ?_, ?_, ?_⟩
  · intro ge e₀ initial e m run
    obtain ⟨found, valid, extent⟩ := local_binding r run
    refine ⟨found, frame_fresh _ _, valid, extent, fun le => ?_⟩
    have h := exact_local ge e le m found
    exact ⟨h, h.address⟩
  · intro ge initial e m run
    exact allocated_frame_releases run (Frame.names_unique _ _ _)
  · intro ge initial e m before after run free ofs k p inside
    apply local_released ge (local_binding r run).1 free ofs k p
    rw [(scalar_layout _ _).1]
    exact inside

end LeanC.Native
