import LeanC.Contract.RecordClient
import LeanC.Clight.Integer

/-! A checked scalar argument can read the caller's saved scalar and
the current count. No other integer slots are initialized by this rule. -/
namespace LeanC.Procedure
open Clight Clight.IntegerModel

def Argument.inputs (gs : List Type) (n : Nat) (c : Int) : IntegerBindings := fun i =>
  if i = gs.length + 1 then some (.s32,c)
  else if i = gs.length + 2 then some (.u64,n) else none

structure Argument (gs : List Type) where
  term : IntegerTerm (ScopedDraft (gs ++ RecordClient.formals)) (.fixed .s32)
  value : Nat → Int → Int
  evaluates : ∀ (n : Nat) (c : Int), InRange .u64 n → InRange .s32 c →
    term.Evaluates (Argument.inputs gs n c) (value n c)

namespace Argument
variable (gs : List Type)

def scalar : CVarRef (ScopedDraft (gs ++ RecordClient.formals)) CInt32Type :=
  ⟨gs.length+1,by
    change (gs ++ RecordClient.formals)[gs.length+1]? = _
    rw [List.getElem?_append_right (by omega),Nat.add_sub_cancel_left]
    rfl⟩

def count : CVarRef (ScopedDraft (gs ++ RecordClient.formals)) CUInt64Type :=
  ⟨gs.length+2,by
    change (gs ++ RecordClient.formals)[gs.length+2]? = _
    rw [List.getElem?_append_right (by omega),Nat.add_sub_cancel_left]
    rfl⟩

def forward : Argument gs where
  term := .temp (scalar gs)
  value _ c := c
  evaluates _ _ _ hc := .temp _ (by simp [inputs,scalar,IntegerDecl.kind]) hc

def constant (d : Int) (fits : InRange .s32 d) : Argument gs where
  term := .literal .s32 d fits
  value _ _ := d
  evaluates _ _ _ _ := .literal _ _ _

def fromCount : Argument gs where
  term := .cast .s32 (.temp (d := .fixed .u64) (count gs))
  value n _ := convertInt .s32 n
  evaluates _ _ hn _ := .cast _ (.temp _ (by simp [inputs,count,IntegerDecl.kind]) hn)

end Argument
end LeanC.Procedure
