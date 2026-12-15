; ERROR: NZCV is the only supported case for MRS
; changing the rounding mode at run time is rejected, since the lifter
; assumes round to nearest, ties to even
declare void @llvm.set.rounding(i32)
define void @f(i32 %m) {
  call void @llvm.set.rounding(i32 %m)
  ret void
}
