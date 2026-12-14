; the backend turns llvm.memset.p0.i32 into a call to memset, which is
; lifted as llvm.memset.p0.i64, which the source does not have
define void @f(ptr %p, i8 %n) {
  %m = zext i8 %n to i32
  call void @llvm.memset.p0.i32(ptr %p, i8 0, i32 %m, i1 false)
  ret void
}
