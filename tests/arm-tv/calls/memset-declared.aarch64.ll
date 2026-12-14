; the backend turns llvm.memset into a call to memset, which the source
; also declares
declare ptr @memset(ptr, i32, i64)
define void @f(ptr %p, i8 %n) {
  %m = zext i8 %n to i64
  call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 %m, i1 false)
  ret void
}
