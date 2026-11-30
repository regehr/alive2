define void @src(ptr %d, ptr %s) {
  call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 4, i1 true)
  ret void
}

define void @tgt(ptr %d, ptr %s) {
  %v = load volatile i32, ptr %s, align 1
  store volatile i32 %v, ptr %d, align 1
  ret void
}

; ERROR: Source is more defined than target
