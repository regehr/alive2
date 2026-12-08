; Passing a different local block with different contents
declare void @h(ptr)

define void @src() {
  %a = alloca [8 x i8]
  %b = alloca [8 x i8]
  store i8 1, ptr %a
  store i8 2, ptr %b
  call void @h(ptr %a)
  ret void
}

define void @tgt() {
  %a = alloca [8 x i8]
  %b = alloca [8 x i8]
  store i8 1, ptr %a
  store i8 2, ptr %b
  call void @h(ptr %b)
  ret void
}

; ERROR: Source is more defined than target
