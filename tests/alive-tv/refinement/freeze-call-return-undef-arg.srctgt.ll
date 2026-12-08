; ERROR: Value mismatch

declare void @g(i32, i32)

define i32 @src() {
  %x = freeze i32 poison
  call void @g(i32 %x, i32 undef)
  ret i32 %x
}

define i32 @tgt() {
  call void @g(i32 0, i32 undef)
  ret i32 1
}
