; A store to a local block passed to a call isn't dead
declare void @h(ptr)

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

; ERROR: Source is more defined than target
