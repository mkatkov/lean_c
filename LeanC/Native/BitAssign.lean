import LeanC.Native.BitReload

namespace LeanC.Native.Aggregate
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
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

namespace Packed

variable {sz : intsize} {sg : signedness} {p w : Z} {m after : mem} {b : block} {o : ptrofs}
    {ty : Ctypes.type} {v x : val}

theorem store_exists (prior : Cop.load_bitfield ty sz sg p w m (.Vptr b o) v)
    (writable : Mem.valid_access m (Cop.chunk_for_carrier sz) b (Ptrofs.unsigned o) .Writable)
    (n : Int.int) :
    ∃ next, Cop.store_bitfield ty sz sg p w m (.Vptr b o) (.Vint n) next
      (.Vint (Cop.bitfield_normalize sz sg w n)) := by
  cases prior with
  | load_bitfield_intro _ _ _ _ _ _ _ _ c pos width fits sign load =>
    obtain ⟨next, stored⟩ := Mem.valid_access_store _ _ _ _
      (.Vint (Int.bitfield_insert (Cop.first_bit sz p w) w c n)) writable
    exact ⟨next, .store_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ pos width fits sign load stored⟩

theorem unique {other : mem} {y : val}
    (left : Cop.store_bitfield ty sz sg p w m (.Vptr b o) x after v)
    (right : Cop.store_bitfield ty sz sg p w m (.Vptr b o) x other y) :
    after = other ∧ v = y := by
  cases left with
  | store_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ load store =>
    cases right with
    | store_bitfield_intro _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ load' store' =>
      cases Option.some.inj (load.symm.trans load')
      exact ⟨Option.some.inj (store.symm.trans store'), rfl⟩

variable {ge : genv} {e : env} {le : temp_env} {a rhs : expr}

theorem exact_step {y : val}
    (loc : ExactLocation ge e le m a b o (.Bits sz sg p w))
    (arg : ExactValue ge e le m rhs y)
    (cast : Cop.sem_cast y (typeof rhs) (typeof a) m = some x)
    (write : Cop.store_bitfield (typeof a) sz sg p w m (.Vptr b o) x after v)
    (xi : ExternalCalls) fn k tr next :
    step1 xi ge (.State fn (.Sassign a rhs) k e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip k e le after := by
  constructor
  · intro run
    cases run with
    | step_assign _ _ _ _ _ _ _ _ _ _ _ _ _ place evaluated converted assigned =>
      obtain ⟨rfl, rfl, rfl⟩ := (loc _ _ _).mp place
      cases (arg _).mp evaluated
      cases Option.some.inj (cast.symm.trans converted)
      cases assigned with
      | assign_loc_bitfield _ _ _ _ _ _ _ stored =>
        rw [(unique stored write).1]
        exact ⟨rfl, rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl, rfl⟩
    exact .step_assign _ _ _ _ _ _ _ _ _ _ _ _ _ ((loc _ _ _).mpr ⟨rfl,rfl,rfl⟩)
      ((arg _).mpr rfl) cast (.assign_loc_bitfield _ _ _ _ _ _ _ write)

end Packed
end LeanC.Native.Aggregate
