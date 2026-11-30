; A volatile store to regular, writable memory writes the stored value.
@g = global i32 0

define i32 @src(i32 %x) {
  store volatile i32 %x, ptr @g
  %v = load i32, ptr @g
  ret i32 %v
}

define i32 @tgt(i32 %x) {
  store volatile i32 %x, ptr @g
  ret i32 %x
}
