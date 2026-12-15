; ERROR: NZCV is the only supported case for MRS
declare i32 @llvm.get.rounding()
define i32 @f() {
  %r = call i32 @llvm.get.rounding()
  ret i32 %r
}
