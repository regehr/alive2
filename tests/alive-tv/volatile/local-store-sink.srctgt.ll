; Stores to non-escaped locals can move across volatile ops.
define i32 @src(ptr %p, i32 %x) {
  %a = alloca i32
  store i32 %x, ptr %a
  %v = load volatile i32, ptr %p
  %b = load i32, ptr %a
  %r = add i32 %v, %b
  ret i32 %r
}

define i32 @tgt(ptr %p, i32 %x) {
  %v = load volatile i32, ptr %p
  %r = add i32 %v, %x
  ret i32 %r
}
