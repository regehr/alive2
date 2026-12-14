; CHECK: 1 correct transformations
;
; bitreverse becomes rev8 followed by brev8
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define i64 @f(i64 %a) #0 {
  %r = call i64 @llvm.bitreverse.i64(i64 %a)
  ret i64 %r
}

attributes #0 = { "target-features"="+zbkb" }
