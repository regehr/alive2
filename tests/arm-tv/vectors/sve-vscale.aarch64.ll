; CHECK: ERROR: scalable vectors and llvm.vscale are not supported on AArch64
;
; llc used to abort with "Cannot select" on llvm.vscale.
define i64 @f() {
  %v = call i64 @llvm.vscale.i64()
  ret i64 %v
}
