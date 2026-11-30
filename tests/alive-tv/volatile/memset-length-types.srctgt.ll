; Used to crash: volatile memsets with different length types were
; recorded as the same event.
define void @src(ptr %p, i32 %n, i64 %m) {
  call void @llvm.memset.p0.i32(ptr %p, i8 0, i32 %n, i1 true)
  call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 %m, i1 true)
  ret void
}

define void @tgt(ptr %p, i32 %n, i64 %m) {
  call void @llvm.memset.p0.i32(ptr %p, i8 0, i32 %n, i1 true)
  call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 %m, i1 true)
  ret void
}
