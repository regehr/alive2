; CHECK: ERROR: scalable vectors and llvm.vscale are not supported on AArch64
;
; llc used to abort legalizing the scalable return value.
define <vscale x 4 x i32> @f(<vscale x 4 x i32> %a) {
  ret <vscale x 4 x i32> %a
}
