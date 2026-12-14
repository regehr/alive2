; CHECK: 1 correct transformations
;
; llvm.clmul.i64 becomes clmul
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define i64 @f(i64 %a, i64 %b) #0 {
  %r = call i64 @llvm.clmul.i64(i64 %a, i64 %b)
  ret i64 %r
}

attributes #0 = { "target-features"="+zbc" }
