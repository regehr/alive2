declare void @f(ptr) memory(inaccessiblemem: write) willreturn nounwind

define i32 @src(ptr %p) {
  %a = alloca i32
  call void @f(ptr %a)
  %v = load volatile i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p) {
  %a = alloca i32
  %v = load volatile i32, ptr %p
  call void @f(ptr %a)
  ret i32 %v
}

; ERROR: Source is more defined than target
