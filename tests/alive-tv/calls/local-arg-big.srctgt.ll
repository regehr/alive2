; A large local block passed to a call (checked at a single symbolic offset)
declare void @h(ptr)

define void @src() {
  %a = alloca [128 x i8]
  %p = getelementptr i8, ptr %a, i64 100
  store i8 1, ptr %p
  call void @h(ptr %a)
  ret void
}

define void @tgt() {
  %a = alloca [128 x i8]
  %p = getelementptr i8, ptr %a, i64 100
  store i8 2, ptr %p
  call void @h(ptr %a)
  ret void
}

; ERROR: Source is more defined than target
