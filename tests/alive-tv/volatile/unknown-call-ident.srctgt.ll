declare void @f() willreturn nounwind

define i32 @src(ptr %p) {
  %v = load volatile i32, ptr %p
  call void @f()
  %w = load volatile i32, ptr %p
  call void @f()
  %r = add i32 %v, %w
  ret i32 %r
}

define i32 @tgt(ptr %p) {
  %v = load volatile i32, ptr %p
  call void @f()
  %w = load volatile i32, ptr %p
  call void @f()
  %r = add i32 %v, %w
  ret i32 %r
}
