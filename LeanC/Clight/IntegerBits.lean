import LeanC.Clight.IntegerModel

namespace LeanC.Clight.IntegerModel

theorem truthInt_range (b : Bool) : InRange .s32 (truthInt b) := by cases b <;> decide

theorem unary_range {op k x z} (defined : unaryAt op k x = some z) :
    InRange (unaryResultKind op k) z := by
  cases op with
  | opposite =>
    cases k <;> first
      | exact (checkInt_some.mp defined).1 ▸ (checkInt_some.mp defined).2
      | cases Option.some.inj defined; apply convert_range
  | complement => cases Option.some.inj defined; apply convert_range
  | logicalNot => cases Option.some.inj defined; apply truthInt_range

end LeanC.Clight.IntegerModel
