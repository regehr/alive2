; CHECK: ERROR: scalable vectors and llvm.vscale are not supported on AArch64
;
; llc used to abort scalarizing a scalable vector built in the body.
define i64 @f(i64 %a, ptr %p) {
  %v = insertelement <vscale x 2 x i64> poison, i64 %a, i64 0
  store <vscale x 2 x i64> %v, ptr %p
  ret i64 0
}
