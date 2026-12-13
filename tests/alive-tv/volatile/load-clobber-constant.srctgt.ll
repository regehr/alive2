; A volatile load can't modify constant memory.
@c = constant i32 5

define i32 @src() {
  %v = load volatile i32, ptr @c
  %w = load i32, ptr @c
  ret i32 %w
}

define i32 @tgt() {
  %v = load volatile i32, ptr @c
  ret i32 5
}
