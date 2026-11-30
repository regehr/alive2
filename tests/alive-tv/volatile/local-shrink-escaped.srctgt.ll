declare void @f(ptr)
define void @src(i32 %x) {
  %a = alloca i64
  store volatile i32 %x, ptr %a
  call void @f(ptr %a)
  ret void
}
define void @tgt(i32 %x) {
  %a = alloca i32
  store volatile i32 %x, ptr %a
  call void @f(ptr %a)
  ret void
}

; ERROR: Source is more defined than target
