namespace LeanC.Clight

/-- Exact model source compiled into this Lean library. -/
def modelSource := include_str "I32Model.v"

def integerModelSource := include_str "IntegerModel.v"

def floatModelSource := include_str "FloatModel.v"

def objectModelSource := include_str "ObjectModel.v"

def allocationProgramSource := include_str "AllocationProgram.v"

end LeanC.Clight
