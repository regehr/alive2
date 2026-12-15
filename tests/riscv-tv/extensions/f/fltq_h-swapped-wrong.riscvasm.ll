; CHECK: 1 incorrect transformations
; the operands are swapped
define i64 @fltq_h(half noundef %a, half noundef %b) {
  %c = fcmp olt half %b, %a
  %r = zext i1 %c to i64
  ret i64 %r
}
