; Storing to uninitialized memory of a local block passed to a call refines
; it, and the callee can't read what's stored after the call
declare void @h(ptr)

define void @src() {
  %a = alloca [8 x i8]
  %b = alloca [128 x i8]
  %p = getelementptr i8, ptr %b, i64 100
  store i8 3, ptr %p
  call void @h(ptr %a)
  call void @h(ptr %b)
  store i8 1, ptr %a
  ret void
}

define void @tgt() {
  %a = alloca [8 x i8]
  %b = alloca [128 x i8]
  %p = getelementptr i8, ptr %b, i64 100
  store i8 3, ptr %p
  store i8 7, ptr %a
  call void @h(ptr %a)
  call void @h(ptr %b)
  ret void
}
