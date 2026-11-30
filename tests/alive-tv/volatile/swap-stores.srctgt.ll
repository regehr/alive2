define void @src(ptr %p, ptr %q) {
  store volatile i32 0, ptr %p
  store volatile i32 1, ptr %q
  ret void
}

define void @tgt(ptr %p, ptr %q) {
  store volatile i32 1, ptr %q
  store volatile i32 0, ptr %p
  ret void
}

; ERROR: Source is more defined than target
