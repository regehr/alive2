; ldp with pre-indexing, of two X registers
define i64 @f(ptr %p) {
  %a = getelementptr i8, ptr %p, i64 16
  %b = getelementptr i8, ptr %p, i64 24
  %x = load i64, ptr %a
  %y = load i64, ptr %b
  %r = add i64 %x, %y
  ret i64 %r
}
