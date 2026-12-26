import LeanC.Contracts
import Tests.TestNestedHistory
import Tests.TestContractContext

/-! A lawful model whose joint cap misses a component, and a registered
table read whose sequence satisfies two different kinds of extension. -/
namespace TestSequenceExtensions
open LeanC LeanC.Contracts
open LeanC.Contracts.Sequence (permitted substitute subset exact_join)

/- A model observing just the final operation's value satisfies all
existing SourceLaw fields. Its global cap can miss an earlier excess. -/
namespace Last
structure Value where
  val : Nat
instance : CResourceType Value := ⟨True⟩
instance : CResource Value where
  zero := ⟨0⟩
  seqCombine _ y := y
  branchCombine x y := ⟨max x.val y.val⟩

def law : SourceLaw Value where
  covers x y := x.val ≤ y.val
  selected := id
  merge _ _ := ⟨Nat.le_max_left _ _,Nat.le_max_right _ _⟩
  refl _ := Nat.le_refl _
  trans := Nat.le_trans
  empty _ := Nat.zero_le _
  seq _ h := h
  yes _ h := Nat.le_trans h (Nat.le_max_left _ _)
  no _ h := Nat.le_trans h (Nat.le_max_right _ _)

theorem counterexample : law.covers (CResource.seqCombine ⟨1⟩ ⟨0⟩) ⟨0⟩ ∧
    ¬ law.covers ⟨1⟩ ⟨0⟩ :=
  ⟨Nat.le_refl _,Nat.not_succ_le_zero _⟩
end Last

open LeanC.Clight LeanC.Native.Static
open LeanC.Contracts.Table LeanC.Contracts.TableRead

namespace Example
open TestNestedHistory TestWriteHistory.Examples Examples.CopyIndex
open LeanC.Contracts.Composition

abbrev one := loaded repeated inputs index
abbrev both := join pass one (fun _ => one)
abbrev read := readSpec spec inputs

def exactLog (n : Nat) : Extra lit :=
  fun rs => ∀ r, rs r → r.history = List.replicate n dst

/-- An extension that fails on either operand is guaranteed on every
substitution satisfying the two read specifications. -/
theorem four : ¬ exactLog 4 one ∧ exactLog 4 both := by
  constructor
  · intro h
    have eq := h _ ⟨(),rfl⟩
    exact absurd (congrArg List.length eq) (by decide)
  · apply substitute (a := read) (b := read) verified.checked.toHolds
      verified.checked.toHolds (exactLog 4) (fun _ _ sub h r hr => h r (sub r hr))
    rintro _ ⟨x,y,z,hx,hy,_,_,_,rfl⟩
    obtain ⟨_,left,_⟩ := hx.2.2.2
    obtain ⟨_,right,_⟩ := hy.2.2.2
    change x.history ++ y.history = _
    change x.history = [dst,dst] at left
    change y.history = [dst,dst] at right
    rw [left,right]
    rfl

theorem later : ∀ i s x m, read.requires i s → read.ensures i s x m → read.requires i m := by
  rintro _ _ _ _ ⟨i,initial⟩ ⟨_,⟨_,same⟩,_⟩
  exact ⟨i,same.trans initial⟩

private theorem allowed_read {r : TableRun lit} (h : permitted read r) :
    r = ⟨(),initial,0,initial,[dst,dst]⟩ := by
  obtain ⟨⟨i,start⟩,⟨j,⟨idx,same⟩,load⟩,_,⟨_,log,_⟩⟩ := h
  have chosen : j = middle := Fin.ext (Int.ofNat_inj.mp idx)
  have a : r.initial = initial := start
  have b : r.final = initial := same.trans a
  have c : r.result = 0 := by rw [load,chosen,b]; rfl
  have d : r.history = [dst,dst] := log
  cases r
  simp_all

theorem exact_behavior : both = join pass (permitted read) (fun _ => permitted read) := by
  apply exact_join verified.checked.toHolds verified.checked.toHolds later
  rintro _ _ ⟨x,y,_,hx,hy,_,_,p,rfl⟩ ⟨w,z,_,hw,hz,_,_,q,rfl⟩ _ _
  rw [← Option.some.inj (show some y.result = _ from p),
    ← Option.some.inj (show some z.result = _ from q),
    allowed_read hx,allowed_read hy,allowed_read hw,allowed_read hz]

/-- An existence requirement cannot follow from an upper bound alone.
Here equality licenses it, including the particular result and history. -/
def witnessed : Extra lit := fun rs => rs ⟨(),initial,0,initial,[dst,dst,dst,dst]⟩

theorem witness : ¬ Hereditary witnessed ∧ witnessed both := by
  have singleRun : permitted read ⟨(),initial,0,initial,[dst,dst]⟩ := by
    have h := subset verified.checked.toHolds _ ⟨(),rfl⟩
    exact allowed_read h ▸ h
  have yes : witnessed both := by
    rw [exact_behavior]
    exact ⟨_,_,_,singleRun,singleRun,rfl,rfl,rfl,rfl⟩
  exact ⟨fun h => h both (fun _ => False) (fun _ f => f.elim) yes,yes⟩

def prices := TestContractContext.prices (fun _ site =>
  if site.slot = callee.toNat then
    (CFunc.withSteps.{0} repeated admitted).price .steps 0
      (TestContractContext.prices (fun _ _ => ⟨0⟩))
  else ⟨0⟩)

abbrev limited (cap : Nat) := ctx.limiting prices countLaw ⟨cap⟩
abbrev single (cap : Nat) := CExpr.VerifiedTableRead (p := imageOfWriter) (slot := 0)
  (b := repeated) (limits := constantContext []) (ready := admitted)
  (limited cap) spec rfl inputs index

theorem individual (cap : Nat) : single cap ↔ 2 ≤ cap := by
  refine (verified.limiting_iff prices countLaw ⟨cap⟩).trans ?_
  change 2 ≤ 2 ∧ 2 ≤ cap ∧ 2 ≤ cap ↔ _
  simp

/-- A model charging zero for the registered writer cannot authorize
the read, even with an arbitrarily large overall cap. -/
theorem underpriced (cap : Nat) :
    let free := TestContractContext.prices (fun _ _ => ⟨0⟩)
    ¬ CExpr.VerifiedTableRead (p := imageOfWriter) (slot := 0)
      (b := repeated) (limits := constantContext []) (ready := admitted)
      (ctx.limiting free countLaw ⟨cap⟩) spec rfl inputs index := by
  intro free use
  have covered := ((verified.limiting_iff free countLaw ⟨cap⟩).mp use).1
  exact (by decide : ¬ 2 ≤ 0) covered

/-- A caller may budget from upper bounds without knowing the exact
individual charges. Both registered calls still need price coverage. -/
theorem advertised (x y : Nat) (left : 2 ≤ x) (right : 2 ≤ y) :
    single (x+y) ∧ CExpr.SequenceProof (limited (x+y)) source none source none := by
  refine ⟨(individual _).mpr (by omega),?_⟩
  exact pair.limit_substitute prices countLaw (x := ⟨x⟩) (y := ⟨y⟩) left right
    (Nat.le_add_right _ _) (Nat.le_add_left _ _) (Nat.le_refl _)

theorem joint (cap : Nat) :
    single cap ∧ CContext.Satisfies (limited cap) (Sequence.spec read read [exactLog 4,witnessed])
      Composition.writes both pair.time pair.cells pair.charges ↔ 4 ≤ cap := by
  have fit : CExpr.SequenceProof (limited cap) source none source none ↔ 4 ≤ cap := by
    refine (pair.one_check prices countLaw ⟨cap⟩ ?_ ?_).trans Iff.rfl
    · exact fun x => Nat.le_add_right _ _
    · exact fun x => Nat.le_add_left _ _
  constructor
  · rintro ⟨h,ok⟩
    exact fit.mp ((Sequence.satisfies_iff h.checked h.checked later _).mp ok).1
  · intro bound
    have h := (individual cap).mpr (by omega)
    refine ⟨h,(Sequence.satisfies_iff h.checked h.checked later _).mpr ⟨fit.mpr bound,?_⟩⟩
    intro q mem
    rcases List.mem_cons.mp mem with rfl | rest
    · exact four.2
    · obtain rfl := List.mem_singleton.mp rest
      exact witness.2

end Example
end TestSequenceExtensions
