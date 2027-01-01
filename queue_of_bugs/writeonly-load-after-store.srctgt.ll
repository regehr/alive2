; A memory(write) function may read back what it wrote, so @src returns 1

define i8 @src(ptr %p) memory(write) {
  store i8 1, ptr %p
  %v = load i8, ptr %p
  ret i8 %v
}

define i8 @tgt(ptr %p) memory(write) {
  unreachable
}

; ERROR: Source is more defined than target
