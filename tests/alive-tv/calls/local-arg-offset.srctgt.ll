; The callee may read bytes before the pointer it gets
declare void @h(ptr)

define void @src() {
  %a = alloca [8 x i8]
  store i8 1, ptr %a
  %p = getelementptr i8, ptr %a, i64 4
  call void @h(ptr %p)
  ret void
}

define void @tgt() {
  %a = alloca [8 x i8]
  store i8 2, ptr %a
  %p = getelementptr i8, ptr %a, i64 4
  call void @h(ptr %p)
  ret void
}

; ERROR: Source is more defined than target
