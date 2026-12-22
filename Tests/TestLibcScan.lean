import LeanC.ByteScan

namespace LeanC.LibcScan
-- Regression cases evaluate the verified reference directly.
example : memchr (n := 0) (fun _ => 9) 9 = none := by decide +kernel
example : memchr (n := 4) (fun i => if i.val = 0 then 0 else 255) (-1) = some 1 := by decide +kernel
example : memchr (n := 2) (fun i => i.val) 256 = some 0 := by decide +kernel
example : memchr (n := 4) (fun i => i.val) 3 = some 3 := by decide +kernel
example : memchr (n := 4) (fun i => i.val) 4 = none := by decide +kernel
example : memcmp (n := 0) (fun _ => 0) (fun _ => 1) = 0 := by decide +kernel
example : memcmp (n := 3) (fun i => if i.val = 1 then 255 else 0)
    (fun i => if i.val = 2 then 255 else 0) = 255 := by decide +kernel
example : memcmp (n := 2) (fun _ => 0) (fun _ => 255) = -255 := by decide +kernel

end LeanC.LibcScan
