import LeanC.StaticConstruction
import LeanC.Native.CertifiedComputedIndex
import LeanC.Native.ScalarConstruction

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident globdef init_data_list_size prog_defmap_norepet)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Coqlib (list_norepet)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Values (block)

/-- Input slots come first, then one expression temporary, then globals
in pool order. Even equal table contents get distinct storage. -/
def poolId (slots pos : Nat) := tempId (slots + 1 + pos)

theorem poolId_injective {slots i j : Nat} (same : poolId slots i = poolId slots j) : i = j :=
  Nat.add_left_cancel (tempId_injective same)

def definitions (slots : Nat) (lits : List CheckedStaticLiteral) :
    List (ident × globdef Clight.fundef Ctypes.type) :=
  List.ofFn fun i : Fin lits.length => (poolId slots i, .Gvar (global lits[i].source))

/-- Only the global environment of this fragment is used. It reserves a
fresh name after the last global for the enclosing program's entry. -/
def poolProgram (slots : Nat) (lits : List CheckedStaticLiteral) : Clight.program :=
  ⟨definitions slots lits, [], poolId slots lits.length, [], PTree.empty _, rfl⟩

variable {slots : Nat} {lits : List CheckedStaticLiteral} {lit : CheckedStaticLiteral} {pos : Nat}

theorem poolNames (slots : Nat) (lits : List CheckedStaticLiteral) :
    list_norepet ((definitions slots lits).map Prod.fst) := by
  have distinct : ((definitions slots lits).map Prod.fst).Nodup := by
    simp only [definitions,List.map_ofFn,Function.comp_def]
    apply List.nodup_iff_eq_of_getElem_eq.mpr
    intro i j hi hj same
    rw [List.getElem_ofFn hi,List.getElem_ofFn hj] at same
    exact poolId_injective same
  generalize (definitions slots lits).map Prod.fst = names at *
  induction names with
  | nil => exact .nil _
  | cons hd tl ih =>
    obtain ⟨fresh,rest⟩ := List.nodup_cons.mp distinct
    exact .cons hd fresh (ih rest)

theorem installedAt (slots : Nat) (found : lits[pos]? = some lit) :
    Installed (poolProgram slots lits) (poolId slots pos) lit.source := by
  apply prog_defmap_norepet _ _ (image (poolProgram slots lits)) _ _ (poolNames slots lits)
  obtain ⟨lt,rfl⟩ := List.getElem?_eq_some_iff.mp found
  exact List.mem_ofFn.mpr ⟨⟨pos,lt⟩,rfl⟩

theorem initPool (slots : Nat) (lits : List CheckedStaticLiteral) :
    ∃ m, Genv.init_mem (image (poolProgram slots lits)) = some m := by
  apply init_exists
  intro id v member
  change (id, .Gvar v) ∈ definitions slots lits at member
  obtain ⟨i,eq⟩ := List.mem_ofFn.mp member
  cases eq
  exact ⟨lits[i].source,rfl⟩

def initializerBytes : ident × globdef Clight.fundef Ctypes.type → Nat
  | (_, .Gvar g) => (intOfZ (init_data_list_size g.gvar_init)).toNat
  | (_, .Gfun _) => 0

/-- The byte projection counts the data of all initializers, including
string terminators. The total excludes padding between separate blocks. -/
theorem poolBytes (slots : Nat) (lits : List CheckedStaticLiteral) :
    poolCells (lits.map byteEntry) =
      ((image (poolProgram slots lits)).prog_defs.map initializerBytes).sum := by
  have exactSize (l : CheckedStaticLiteral) :
      (byteEntry l).cells = (intOfZ (init_data_list_size (global l.source).gvar_init)).toNat := by
    rw [byteEntry_size,← globalBytes_exact,Int.toNat_natCast]
    rfl
  change poolCells (lits.map byteEntry) = ((definitions slots lits).map initializerBytes).sum
  unfold poolCells definitions
  rw [List.map_map,List.map_ofFn]
  apply congrArg List.sum
  calc
    _ = List.ofFn (fun i : Fin lits.length => (byteEntry lits[i]).cells) := by
      have h := List.map_ofFn (f := fun i : Fin lits.length => lits[i])
        (g := fun l => (byteEntry l).cells)
      erw [List.ofFn_getElem (xs := lits)] at h
      exact h
    _ = _ := by
      apply congrArg List.ofFn
      funext i
      exact exactSize lits[i]

theorem poolFresh (ds : List FrameDecl) (slots pos : Nat) (room : ds.length ≤ slots)
    (select : FrameDecl → Option ScalarDecl) :
    poolId slots pos ∉ (Frame.declarations select 0 ds).map Prod.fst := by
  intro member
  obtain ⟨i,d,eq,found⟩ := Frame.declaration_origin select 0 ds member
  have := tempId_injective eq
  obtain ⟨decl,atSlot,_⟩ := Option.bind_eq_some_iff.mp found
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp atSlot
  omega

theorem differentBlocks {ge : genv} {m₁ m₂ : mem} {s t : StaticLiteral} {b c : block}
    {i j : Nat} {x y} (distinct : i ≠ j)
    (left : Initialized ge (poolId slots i) s m₁ b x)
    (right : Initialized ge (poolId slots j) t m₂ c y) : b ≠ c := by
  intro eq
  subst c
  exact distinct (poolId_injective (ge.genv_genv.genv_vars_inj _ _ left.symbol right.symbol))

/-- Every position has its own block in the same initialized memory.
Frame entry and release preserve all contents and permissions. -/
theorem poolFrame (slots : Nat) (lits : List CheckedStaticLiteral) (ds : List FrameDecl)
    (room : ds.length ≤ slots) :
    let prog := poolProgram slots lits
    let ge := globalenv prog
    ∃ initial e entered after,
      Genv.init_mem (image prog) = some initial ∧
      alloc_variables ge empty_env initial (Frame.locals ds) e entered ∧
      CompCert4Lean.Common.Memory.Mem.free_list entered (blocks_of_env ge e) = some after ∧
      ∀ {pos lit}, lits[pos]? = some lit →
        let id := poolId slots pos
        ∃ b, PTree.get id e = none ∧ Initialized ge id lit.source initial b ∧
          Initialized ge id lit.source entered b ∧ Initialized ge id lit.source after b := by
  intro prog ge
  obtain ⟨initial,init⟩ := initPool slots lits
  obtain ⟨e,entered,alloc⟩ := allocate_frame ge empty_env initial (Frame.locals ds)
  obtain ⟨after,freed⟩ := allocated_frame_releases alloc (Frame.names_unique _ _ _)
  refine ⟨initial,e,entered,after,init,alloc,freed,?_⟩
  intro pos lit found id
  obtain ⟨b,ready⟩ := global_initialized (installedAt slots found) init
  have inside := ready.enter alloc
  exact ⟨b,unshadowed alloc (poolFresh ds slots pos room _),ready,inside,inside.release freed⟩

private theorem symbolPresent (slots : Nat) (found : lits[pos]? = some lit) :
    (Genv.find_symbol (globalenv (poolProgram slots lits)).genv_genv (poolId slots pos)).isSome := by
  obtain ⟨m,init⟩ := initPool slots lits
  obtain ⟨_,ready⟩ := global_initialized (installedAt slots found) init
  rw [ready.symbol]
  rfl

/-- A block is determined by the declaration, independently of the source
input. The lookup uses the actual CompCert global environment. -/
def poolBlock (slots : Nat) (found : lits[pos]? = some lit) : block :=
  (Genv.find_symbol (globalenv (poolProgram slots lits)).genv_genv (poolId slots pos)).get
    (symbolPresent slots found)

theorem block_eq (found : lits[pos]? = some lit) {m : mem} {b : block}
    (h : Initialized (globalenv (poolProgram slots lits)) (poolId slots pos) lit.source m b) :
    poolBlock slots found = b :=
  Option.some.inj ((Option.some_get (symbolPresent slots found)).trans h.symbol)

/-- No memory, symbol, binding or visibility hypotheses are assumed in
this theorem. The same frame witnesses every position in the pool. -/
theorem realized (slots : Nat) (lits : List CheckedStaticLiteral) (ds : List FrameDecl)
    (room : ds.length ≤ slots) :
    let prog := poolProgram slots lits
    let ge := globalenv prog
    ∃ initial e entered after,
      Genv.init_mem (image prog) = some initial ∧
      alloc_variables ge empty_env initial (Frame.locals ds) e entered ∧
      CompCert4Lean.Common.Memory.Mem.free_list entered (blocks_of_env ge e) = some after ∧
      ∀ {pos lit} (found : lits[pos]? = some lit),
        let id := poolId slots pos
        let b := poolBlock slots found
        PTree.get id e = none ∧ Initialized ge id lit.source initial b ∧
          Initialized ge id lit.source entered b ∧ Initialized ge id lit.source after b := by
  obtain ⟨m,e,entered,after,init,alloc,freed,all⟩ := poolFrame slots lits ds room
  refine ⟨m,e,entered,after,init,alloc,freed,?_⟩
  intro pos lit found
  obtain ⟨b,visible,ready,run,kept⟩ := all found
  dsimp only
  rw [block_eq found ready]
  exact ⟨visible,ready,run,kept⟩

end LeanC.Native.Static
