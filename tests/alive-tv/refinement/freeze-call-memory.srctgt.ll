; ERROR: Mismatch in memory

declare void @g(i32)

define void @src(ptr %p) {
  %x = freeze i32 poison
  call void @g(i32 %x)
  store i32 %x, ptr %p
  ret void
}

define void @tgt(ptr %p) {
  call void @g(i32 0)
  store i32 1, ptr %p
  ret void
}
