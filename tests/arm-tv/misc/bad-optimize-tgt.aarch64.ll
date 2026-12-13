; TEST-ARGS: -optimize-tgt=bogus
; CHECK: ERROR running LLVM optimizations:
; CHECK: unknown pass name 'bogus'
define i32 @f(i32 %a) { ret i32 %a }
