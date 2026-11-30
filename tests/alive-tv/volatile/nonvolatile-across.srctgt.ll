; Non-volatile loads of other locations can be forwarded across volatile ops.
@g = global i32 0
@h = global i32 0

define i32 @src() {
  %a = load i32, ptr @g
  %v = load volatile i32, ptr @h
  store volatile i32 %v, ptr @h
  %b = load i32, ptr @g
  %r = add i32 %a, %b
  ret i32 %r
}

define i32 @tgt() {
  %a = load i32, ptr @g
  %v = load volatile i32, ptr @h
  store volatile i32 %v, ptr @h
  %r = add i32 %a, %a
  ret i32 %r
}
