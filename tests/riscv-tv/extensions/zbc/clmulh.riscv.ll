; CHECK: 1 correct transformations
;
; the high half of a 128-bit carry-less product becomes clmulh
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define i64 @f(i64 %a, i64 %b) #0 {
  %x = zext i64 %a to i128
  %y = zext i64 %b to i128
  %m = call i128 @llvm.clmul.i128(i128 %x, i128 %y)
  %h = lshr i128 %m, 64
  %r = trunc i128 %h to i64
  ret i64 %r
}

attributes #0 = { "target-features"="+zbc" }
