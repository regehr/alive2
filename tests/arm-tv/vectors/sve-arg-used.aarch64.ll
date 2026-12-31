; CHECK: ERROR: scalable vectors and llvm.vscale are not supported on AArch64
;
; llc used to abort legalizing the scalable argument once it is used.
define i64 @f(<vscale x 2 x i64> %v) {
  %e = extractelement <vscale x 2 x i64> %v, i64 0
  ret i64 %e
}
