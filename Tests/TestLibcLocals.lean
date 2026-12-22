import LeanC.Native.ParameterReturn
import LeanC.Native.HeapAssignment
import LeanC.Native.CopyExecution

/-!
A C declaration for a Clight temporary changes the execution model.
Can a local assignment reproduce a temporary update while preserving
other live values and the caller's memory? Use the existing parameter
bindings for the typed datum, with a fresh allocation for each local.
Only parameters are initialized at function entry.
-/
namespace Tests.LibcLocals
open LeanC LeanC.Native LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Fresh declarations, unchanged permissions since allocation and
untouched caller blocks. The witness memory precedes parameter binding. -/
structure Active (g : genv) (decls : List (ident × Ctypes.type))
    (initial : mem) (e : env) (m : mem) : Prop where
  unique : (decls.map Prod.fst).Nodup
  allocated : ∃ pre, alloc_variables g empty_env initial decls e pre ∧
    ∀ b off k p, Mem.perm m b off k p ↔ Mem.perm pre b off k p
  preserves : Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial m

/-- Only initialized slots are required to carry values. -/
def Resident (e : env) (m : mem) (a : Binding) : Prop :=
  ∃ b, PTree.get a.id e = some (b,a.type) ∧ Mem.load a.chunk m b .Z0 = some a.datum

variable {g : genv} {e : env} {initial m : mem} {decls : List (ident × Ctypes.type)}
    {a : Binding} {le : temp_env} {rhs : expr} {v : val}

theorem Resident.read (held : Resident e m a) (g : genv) (le : temp_env) :
    ExactValue g e le m (localPlace a.id a.type) a.datum := by
  obtain ⟨b,lookup,load⟩ := held
  exact read_exact (exact_local _ _ _ _ lookup) (.deref_loc_value _ _ (a.mode g) load)

theorem enter (g : genv) (initial : mem) (fn : function) (ps : List Binding)
    (params : fn.fn_params = formals ps)
    (unique : ((formals ps ++ fn.fn_vars).map Prod.fst).Nodup) :
    ∃ e m, Active g (formals ps ++ fn.fn_vars) initial e m ∧ (∀ a ∈ ps, Resident e m a) ∧
      ∀ (xi : ExternalCalls) k tr next,
        step1 xi g (.Callstate (.Internal fn) (actuals ps) k initial) tr next ↔
          tr = E0 ∧ next = .State fn fn.fn_body k e (create_undef_temps fn.fn_temps) m := by
  obtain ⟨env,pre,alloc⟩ := allocate_frame g empty_env initial (formals ps ++ fn.fn_vars)
  have nodup : (ps.map Binding.id).Nodup := by
    rw [List.map_append, names] at unique
    exact (List.nodup_append.mp unique).1
  have write : WritableSlots env pre ps := by
    intro a member
    exact writable_slot alloc unique a (List.mem_append_left _
      (List.mem_map.mpr ⟨a,member,rfl⟩))
  obtain ⟨mid,init⟩ := Parameters.bind nodup (separate alloc unique) write g
  refine ⟨env,mid,⟨unique,⟨pre,alloc,init.permission⟩,?_⟩,init.reads,?_⟩
  · apply Mem.unchanged_on_trans _ _ pre _ (Static.preserves_entry alloc _) _
    apply init.preserves
    intro _ _ _ found _
    obtain ⟨i,_,rfl⟩ := allocated_index alloc unique found
    exact frame_fresh initial i
  · intro xi k tr next
    constructor
    · intro step
      cases step with
      | step_internal_function _ _ _ _ _ _ _ entry =>
        cases entry with
        | intro _ _ other bound temps =>
          rw [params] at other bound
          obtain ⟨rfl,rfl⟩ := alloc_unique alloc other
          cases (init.exact _).mp bound
          cases temps
          exact ⟨rfl,rfl⟩
    · rintro ⟨rfl,rfl⟩
      refine .step_internal_function _ _ _ _ _ _ _ (.intro pre ?_ ?_ ?_ rfl)
      · apply norepet
        simpa only [var_names,params,List.map_append] using unique
      · rw [params]; exact alloc
      · rw [params]; exact (init.exact _).mpr rfl

private theorem noGrowth {pre : mem}
    (perm : ∀ b off k p, Mem.perm m b off k p ↔ Mem.perm pre b off k p) : Extra pre m 0 := by
  intro bytes distinct fresh
  apply Extra.same pre bytes distinct
  intro b here
  have h := fresh b here
  exact ⟨(perm _ _ _ _).mp h.1,h.2⟩

theorem Active.peak (h : Active g decls initial e m) :
    Extra initial m (frameBytes g decls) := by
  obtain ⟨pre,alloc,perm⟩ := h.allocated
  exact (Extra.frame alloc).trans (noGrowth perm)

theorem Active.release (h : Active g decls initial e m) :
    ∃ final, Mem.free_list m (blocks_of_env g e) = some final ∧ Extra initial final 0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial final := by
  obtain ⟨pre,alloc,perm⟩ := h.allocated
  obtain ⟨final,free⟩ := initialized_frame_releases (initialized := m) alloc h.unique
    (fun b off => (perm b off _ _).mpr)
  exact ⟨final,free,Extra.released alloc h.unique (noGrowth perm) free,
    Mem.unchanged_on_trans _ _ m _ h.preserves (frame_release_unchanged alloc h.unique free)⟩

/-- Every allowed step stores the requested value and changes no other
binding. The destination need not have been readable beforehand. -/
theorem Active.assign (h : Active g decls initial e m) (a : Binding)
    (decl : (a.id,a.type) ∈ decls)
    (arg : ExactValue g e le m rhs v)
    (cast : Cop.sem_cast v (typeof rhs) a.type m = some a.datum) :
    ∃ after, Active g decls initial e after ∧ Extra m after 0 ∧ Resident e after a ∧
      (∀ b, b.id ≠ a.id → Resident e m b → Resident e after b) ∧
      ∀ (xi : ExternalCalls) fn k tr next,
        step1 xi g (.State fn (.Sassign (localPlace a.id a.type) rhs) k e le m) tr next ↔
          tr = E0 ∧ next = .State fn .Sskip k e le after := by
  obtain ⟨pre,alloc,perm⟩ := h.allocated
  obtain ⟨b,found,access⟩ := writable_slot alloc h.unique a decl
  have valid : Mem.valid_access m a.chunk b .Z0 Writable :=
    ⟨fun off inside => (perm _ _ _ _).mpr (access.1 off inside),access.2⟩
  obtain ⟨after,store⟩ := Mem.valid_access_store _ _ _ _ a.datum valid
  refine ⟨after,⟨h.unique,⟨pre,alloc,?_⟩,?_⟩,Extra.store store,⟨b,found,?_⟩,?_,
    Heap.assign_step (exact_local _ _ _ _ found) (a.mode g) arg cast store⟩
  · intro loc off k p
    exact Iff.trans ⟨Mem.perm_store_2 _ _ _ _ _ _ store _ _ _ _,
      Mem.perm_store_1 _ _ _ _ _ _ store _ _ _ _⟩ (perm loc off k p)
  · apply Mem.unchanged_on_trans _ _ m _ h.preserves
    obtain ⟨i,_,rfl⟩ := allocated_index alloc h.unique found
    exact Mem.store_unchanged_on _ _ _ _ _ _ _ store (fun _ _ => frame_fresh initial i)
  · rw [Mem.load_store_same _ _ _ _ _ _ store,a.roundtrip]
  · rintro other different ⟨loc,lookup,load⟩
    have apart : loc ≠ b := by
      rintro rfl
      exact different (separate alloc h.unique _ _ _ _ _ lookup found)
    exact ⟨_,lookup,(Mem.load_store_other _ _ _ _ _ _ store _ _ _ (.inl apart)).trans load⟩

open LeanC.Native.Heap.Copy (Runs)

/-- The corresponding local need only be readable once the original
temporary holds a defined datum. No initial bytes are postulated. -/
def Mirrors (temps : List (ident × Ctypes.type)) (regs : temp_env) (e : env) (m : mem) :=
  ∀ i ty, (i,ty) ∈ temps → PTree.get i regs = some .Vundef ∨
    ∃ a : Binding, a.id = i ∧ a.type = ty ∧ PTree.get i regs = some a.datum ∧ Resident e m a

variable {g : genv} {e : env} {initial m : mem} {args temps : List (ident × Ctypes.type)}
    {regs le : temp_env} {rhs : expr} {v : val}

theorem Mirrors.start (temps : List (ident × Ctypes.type)) (e : env) (m : mem) :
    Mirrors temps (create_undef_temps temps) e m := by
  intro i ty declared
  left
  induction temps with
  | nil => contradiction
  | cons name rest ih =>
    obtain ⟨id,t⟩ := name
    by_cases eq : i = id
    · subst i; exact PTree.gss _ _ _
    · erw [create_undef_temps,PTree.gso _ _ eq]
      exact ih ((List.mem_cons.mp declared).resolve_left (fun h => eq (Prod.mk.inj h).1))

theorem Mirrors.read (sim : Mirrors temps regs e m) {i ty}
    (decl : (i,ty) ∈ temps) (held : PTree.get i regs = some v) (known : v ≠ .Vundef)
    (g : genv) (le : temp_env) : ExactValue g e le m (localPlace i ty) v := by
  rcases sim i ty decl with empty | ⟨a,rfl,rfl,h,read⟩
  · exact (known (Option.some.inj (held.symm.trans empty))).elim
  · cases Option.some.inj (held.symm.trans h)
    exact read.read g le

/-- Compare one delivered Sset with its recovered Sassign. Both take
one silent step. Their right sides may differ, but must compute the
same typed value. The relation is ready for the next update. -/
theorem Mirrors.update (sim : Mirrors temps regs e m)
    (active : Active g (args ++ temps) initial e m) (a : Binding)
    (decl : (a.id,a.type) ∈ temps)
    {original : expr} {g₀ : genv} {e₀ : env} {m₀ : mem}
    (before : ExactValue g₀ e₀ regs m₀ original a.datum)
    (now : ExactValue g e le m rhs a.datum) (ty : typeof rhs = a.type)
    (xi : ExternalCalls) (f fn : function) (c k : cont) :
    ∃ after, Active g (args ++ temps) initial e after ∧
      Mirrors temps (PTree.set a.id a.datum regs) e after ∧
      Resident e after a ∧
      (∀ b : Binding, b.id ≠ a.id → Resident e m b → Resident e after b) ∧
      Runs xi g₀ 1 (.State f (.Sset a.id original) c e₀ regs m₀)
        (.State f .Sskip c e₀ (PTree.set a.id a.datum regs) m₀) ∧
      Runs xi g 1 (.State fn (.Sassign (localPlace a.id a.type) rhs) k e le m)
        (.State fn .Sskip k e le after) := by
  have cast : Cop.sem_cast a.datum (typeof rhs) a.type m = some a.datum := by
    rw [ty]
    exact a.self_cast m
  obtain ⟨after,h,space,res,other,assign⟩ :=
    active.assign a (List.mem_append_right _ decl) now cast
  refine ⟨after,h,?_,res,other,
    Runs.next (before.step_set xi f a.id c) (Extra.same _) .done,
    Runs.next (assign xi fn k) space .done⟩
  intro i t named
  by_cases eq : i = a.id
  · subst i
    obtain ⟨pre,alloc,_⟩ := h.allocated
    obtain ⟨j,atSlot⟩ := List.mem_iff_getElem?.mp (List.mem_append_right args named)
    obtain ⟨b,found,load⟩ := res
    have same := (allocated_local alloc h.unique atSlot).1
    exact .inr ⟨a,rfl,(Prod.mk.inj (Option.some.inj (found.symm.trans same))).2,
      PTree.gss _ _ _,b,found,load⟩
  · erw [PTree.gso _ _ eq]
    rcases sim _ _ named with empty | ⟨b,rfl,rfl,held,old⟩
    · exact .inl empty
    · exact .inr ⟨b,rfl,rfl,held,other b eq old⟩

private theorem pair {xi : ExternalCalls} {f : function} {c : cont}
    {s t : statement} {le' le'' : temp_env} {mid after : mem}
    (first : Runs xi g 1 (.State f s (.Kseq t c) e le m) (.State f .Sskip (.Kseq t c) e le' mid))
    (second : Runs xi g 1 (.State f t c e le' mid) (.State f .Sskip c e le'' after)) :
    Runs xi g 4 (.State f (.Ssequence s t) c e le m) (.State f .Sskip c e le'' after) := by
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  have next := Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same mid) second
  apply Total.thenDo first
  rintro xs _ ⟨rfl,silent,len,price⟩
  apply Total.weaken next
  rintro ys last ⟨same,quiet,time,cost⟩
  refine ⟨same,?_,?_,price.seq cost⟩
  · rw [events_append,silent,quiet]; rfl
  · rw [List.length_append,len,time]

/-- Two fresh slots of the types used for the cursor and the signed
difference. Use literal right sides here to isolate storage. Both values
survive the second assignment and the frame can then be released. -/
theorem two_slots (cursor saved : ident) (separate : cursor ≠ saved)
    (x y : Int) (hx : Clight.IntegerModel.InRange .u64 x) (hy : Clight.IntegerModel.InRange .s32 y)
    (active : Active g (args ++ [(cursor,intType .u64),(saved,intType .s32)]) initial e m)
    (xi : ExternalCalls) (fn : function) (c : cont) (le : temp_env) :
    let first := integerLiteral .u64 x
    let second := integerLiteral .s32 y
    let i := localPlace cursor (intType .u64)
    let d := localPlace saved (intType .s32)
    ∃ after final,
      Runs xi g 4 (.State fn (.Ssequence (.Sassign i first) (.Sassign d second)) c e le m)
        (.State fn .Sskip c e le after) ∧
      ExactValue g e le after i (intValue .u64 x) ∧ ExactValue g e le after d (intValue .s32 y) ∧
      Mem.free_list after (blocks_of_env g e) = some final ∧ Extra initial final 0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial final := by
  intro first second i d
  let slots := [(cursor,intType .u64),(saved,intType .s32)]
  let src := create_undef_temps slots
  let a := Binding.mk cursor (.integer (.fixed .u64)) x hx
  let b := Binding.mk saved (.integer (.fixed .s32)) y hy
  have init := Mirrors.start slots e m
  obtain ⟨mid,live,sim,_,_,_,one⟩ := init.update (g₀ := g) (e₀ := e) (m₀ := initial) (le := le)
    active a (.head _) (integerLiteral_exact .u64 x) (integerLiteral_exact .u64 x) rfl
    xi fn fn c (.Kseq (.Sassign d second) c)
  obtain ⟨after,live',sim',_,_,_,two⟩ := sim.update (g₀ := g) (e₀ := e) (m₀ := initial) (le := le)
    live b (.tail _ (.head _)) (integerLiteral_exact .s32 y) (integerLiteral_exact .s32 y) rfl
    xi fn fn c c
  obtain ⟨final,free,cost,kept⟩ := live'.release
  have ix : PTree.get cursor (PTree.set saved b.datum (PTree.set cursor a.datum src)) =
      some (intValue .u64 x) := by
    erw [PTree.gso _ _ separate,PTree.gss]
    rfl
  exact ⟨after,final,pair one two,
    sim'.read (.head _) ix (by intro h; cases h) g le,
    sim'.read (.tail _ (.head _)) (PTree.gss _ _ _) (by intro h; cases h) g le,free,cost,kept⟩

end Tests.LibcLocals
