define i32 @src(ptr %p) {
  %v = load volatile i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p) {
  %v = load volatile i32, ptr %p
  %w = load volatile i32, ptr %p
  ret i32 %v
}

; ERROR: Source is more defined than target
