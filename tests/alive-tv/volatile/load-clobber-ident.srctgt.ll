; The modification made by a volatile load is the same in source and target.
@g = global i32 0

define i32 @src() {
  store i32 1, ptr @g
  %v = load volatile i32, ptr @g
  %w = load i32, ptr @g
  ret i32 %w
}

define i32 @tgt() {
  store i32 1, ptr @g
  %v = load volatile i32, ptr @g
  %w = load i32, ptr @g
  ret i32 %w
}
