define i32 @src(ptr %p, i32 %x) {
  store volatile i32 %x, ptr %p
  %v = load volatile i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p, i32 %x) {
  store volatile i32 %x, ptr %p
  %v = load volatile i32, ptr %p
  ret i32 %v
}
