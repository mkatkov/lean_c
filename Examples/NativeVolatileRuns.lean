import Examples.NativeVolatileMain

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {s last mid : state} {tr : trace} {n : Nat} {m : mem} {le : temp_env}

private theorem advance (edge : step1 xi ge s E0 mid) (rest : starN (step1 xi) ge n mid tr last) :
    starN (step1 xi) ge (n+1) s tr last :=
  .step _ _ _ _ _ _ _ edge rest rfl

private abbrev ret := cont.Kseq finish .Kstop
private abbrev output := cont.Kseq write.code ret
private abbrev test := statement.Sifthenelse (.Etempvar (tempId 3) (intType .s32)) readData.code fallback.code
private abbrev value (x : Int) := intValue .s32 (convertInt .s32 x)
private abbrev final (z : Int) (m : mem) := state.Returnstate (.Vint (word z)) .Kstop m

private theorem return_path (ready : Ready ge empty_env m) {z : Int}
    (held : HoldsInt le (tempId 4) .s32 z) (xi : ExternalCalls) :
    starN (step1 xi) ge 4 (.State fn .Sskip output empty_env le m) [outEvent z] (final z m) := by
  obtain ⟨visible,b,bound⟩ := ready.out
  have arg : ExactValue ge empty_env le m (.Etempvar (tempId 4) (intType .s32)) (intValue .s32 z) :=
    temp_exact _ held.2
  have put := Volatile.write_step (x := convertInt .u8 z) (bound.ready visible le) (convert_range .u8 z)
    arg (int_cast .s32 .u8 held.1 m) xi fn ret
  exact advance (.step_skip_seq _ _ _ _ _ _)
    (.step _ _ _ _ _ _ _ ((put _ _).mpr ⟨rfl,rfl⟩)
      (((after_body xi m held).exact _ _).mpr ⟨rfl,rfl⟩) rfl)

private theorem arm_path (ready : Ready ge empty_env m) (le : temp_env) (xi : ExternalCalls)
    {x z : Int} {tail : trace}
    (arm : (convertInt .s32 x = 0 ∧ tail = [] ∧ z = -1) ∨
      (convertInt .s32 x ≠ 0 ∧ ∃ y, InRange .u32 y ∧ tail = [dataEvent y] ∧ z = convertInt .s32 y)) :
    starN (step1 xi) ge 6 (.State fn test output empty_env (PTree.set (tempId 3) (value x) le) m)
      (Eapp tail [outEvent z]) (final z m) := by
  let le' := PTree.set (tempId 3) (value x) le
  have flagValue : ExactValue ge empty_env le' m (.Etempvar (tempId 3) (intType .s32)) (value x) :=
    temp_exact _ (PTree.gss _ _ _)
  have branch := (flagValue.step_if rfl (convert_range .s32 x) xi fn readData.code fallback.code output _ _).mpr
    ⟨rfl,rfl⟩
  apply advance branch
  rcases arm with ⟨zero,rfl,rfl⟩ | ⟨nz,y,bits,rfl,rfl⟩
  · rw [ite_eq_right (fun nz => nz zero)]
    have lit := integerLiteral_exact (ge := ge) (e := empty_env) (m := m) (le := le') .s32 (-1)
    exact advance ((lit.step_set xi fn (tempId 4) output _ _).mpr ⟨rfl,rfl⟩)
      (return_path ready ⟨by decide,PTree.gss _ _ _⟩ xi)
  · rw [ite_eq_left nz]
    have read := readData.original.step ready.second (by intro bad; cases bad) le' xi fn output
    exact .step _ _ _ _ _ _ _ ((read _ _).mpr ⟨_,⟨y,bits,rfl,rfl⟩,rfl⟩)
      (return_path ready ⟨convert_range _ _,PTree.gss _ _ _⟩ xi) rfl

private theorem Inputs.split {z : Int} (inputs : Inputs tr z) :
    ∃ x tail, InRange .u32 x ∧ tr = flagEvent x :: tail ∧
      ((convertInt .s32 x = 0 ∧ tail = [] ∧ z = -1) ∨
        (convertInt .s32 x ≠ 0 ∧ ∃ y, InRange .u32 y ∧ tail = [dataEvent y] ∧ z = convertInt .s32 y)) := by
  cases inputs with
  | off x fits zero => exact ⟨x,[],fits,rfl,.inl ⟨zero,rfl,rfl⟩⟩
  | on x y fits nz bits => exact ⟨x,_,fits,rfl,.inr ⟨nz,y,bits,rfl,rfl⟩⟩

/-- Every allowed stream of input replies occurs in a real execution
from the same initial state. Both paths take exactly twelve steps. -/
theorem every_input (xi : ExternalCalls) (init : initial_state programWithIO s) {z : Int}
    (inputs : Inputs tr z) :
    starN (step1 xi) ge 12 s (Eapp tr [outEvent z]) (.Returnstate (.Vint (word z)) .Kstop (memoryOf s)) := by
  obtain ⟨m,initial,ready⟩ := initialized
  rw [Main.initial_unique init initial]
  obtain ⟨x,tail,fits,rfl,arm⟩ := inputs.split
  let le := create_undef_temps locals
  have read := readFlag.original.step ready.first (by intro bad; cases bad) le xi fn (.Kseq test output)
  have rest := arm_path ready le xi arm
  have bodyRun : starN (step1 xi) ge 10 (.State fn body ret empty_env le m)
      (Eapp (flagEvent x :: tail) [outEvent z]) (final z m) :=
    advance (.step_seq _ _ _ _ _ _ _) (advance (.step_seq _ _ _ _ _ _ _)
      (.step _ _ _ _ _ _ _ ((read _ _).mpr ⟨_,⟨x,fits,rfl,rfl⟩,rfl⟩)
        (advance (.step_skip_seq _ _ _ _ _ _) rest) rfl))
  exact advance ((Main.enter ge locals (.Ssequence body finish) m xi _ _).mpr ⟨rfl,rfl⟩)
    (advance (.step_seq _ _ _ _ _ _ _) bodyRun)

/-- Source observations coincide with the full set of Clight observations.
The converse uses all_returns and therefore covers runs of arbitrary length. -/
theorem observations_iff (xi : ExternalCalls) (init : initial_state programWithIO s)
    (tr : trace) (r : int) :
    (∃ z, Observation tr z ∧ r = word z) ↔
    ∃ n t, starN (step1 xi) ge n s tr t ∧ final_state t r := by
  constructor
  · rintro ⟨z,⟨first,inputs,rfl⟩,rfl⟩
    exact ⟨12,_,every_input xi init inputs,.intro _ _⟩
  · rintro ⟨_,_,path,done⟩
    exact (all_returns init path done).1

end Examples.NativeVolatile
