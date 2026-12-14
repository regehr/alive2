; CHECK: 1 correct transformations
;
; llvm.clmul.i32 becomes a 64-bit clmul whose low 32 bits are the result
target datalayout = "e-m:e-p:64:64-i64:64-i128:128-n32:64-S128"
target triple = "riscv64"

define signext i32 @f(i32 signext %a, i32 signext %b) #0 {
  %r = call i32 @llvm.clmul.i32(i32 %a, i32 %b)
  ret i32 %r
}

attributes #0 = { "target-features"="+zbc" }
