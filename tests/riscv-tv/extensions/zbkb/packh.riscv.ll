; CHECK: 1 correct transformations
;
; this or of two bytes becomes packh
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define i64 @f(i64 %a, i64 %b) #0 {
  %lo = and i64 %a, 255
  %b8 = and i64 %b, 255
  %hi = shl i64 %b8, 8
  %r = or i64 %lo, %hi
  ret i64 %r
}

attributes #0 = { "target-features"="+zbkb" }
