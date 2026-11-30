define void @src(ptr %p) {
  %v = load volatile i32, ptr %p
  ret void
}

define void @tgt(ptr %p) {
  ret void
}

; ERROR: Source and target don't have the same return domain
