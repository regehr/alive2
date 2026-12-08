; The pointers of a volatile memcpy are observable, so they can't become
; poison, even if 0 bytes are copied.
define void @src(ptr %q) {
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %q, i64 0, i1 true)
  ret void
}

define void @tgt(ptr %q) {
  call void @llvm.memcpy.p0.p0.i64(ptr poison, ptr %q, i64 0, i1 true)
  ret void
}

; ERROR: Source is more defined than target
