; Used to crash: volatile memcpys with different length types were
; recorded as the same event.
define void @src(ptr %d, ptr %s, i32 %n, i64 %m) {
  call void @llvm.memcpy.p0.p0.i32(ptr %d, ptr %s, i32 %n, i1 true)
  call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 %m, i1 true)
  ret void
}

define void @tgt(ptr %d, ptr %s, i32 %n, i64 %m) {
  call void @llvm.memcpy.p0.p0.i32(ptr %d, ptr %s, i32 %n, i1 true)
  call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 %m, i1 true)
  ret void
}
