; CHECK: 1 correct transformations
;
; this or of two 16-bit halves becomes packw
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define signext i32 @f(i32 signext %a, i32 signext %b) #0 {
  %lo = and i32 %a, 65535
  %hi = shl i32 %b, 16
  %r = or i32 %lo, %hi
  ret i32 %r
}

attributes #0 = { "target-features"="+zbkb" }
