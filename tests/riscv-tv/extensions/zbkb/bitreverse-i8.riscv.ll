; CHECK: 1 correct transformations
;
; bitreverse.i8 of a zeroext argument becomes a lone brev8
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define zeroext i8 @f(i8 zeroext %a) #0 {
  %r = call i8 @llvm.bitreverse.i8(i8 %a)
  ret i8 %r
}

attributes #0 = { "target-features"="+zbkb" }
