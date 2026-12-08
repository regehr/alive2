; A variable-sized local block passed to a call
declare void @h(ptr)

define void @src(i64 %n) {
  %a = alloca i8, i64 %n
  store i8 1, ptr %a
  call void @h(ptr %a)
  ret void
}

define void @tgt(i64 %n) {
  %a = alloca i8, i64 %n
  call void @h(ptr %a)
  ret void
}

; ERROR: Source is more defined than target
