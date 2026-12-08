; The callee doesn't read its argument, so the store is dead
declare void @h(ptr) memory(argmem: write)

define void @src() {
  %a = alloca [8 x i8]
  store i8 1, ptr %a
  call void @h(ptr %a)
  ret void
}

define void @tgt() {
  %a = alloca [8 x i8]
  call void @h(ptr %a)
  ret void
}
