define i32 @f(i32 %a, i32 %b, i32 %c, i32 %d) {
  %cf = icmp uge i32 %c, %d
  %ci = zext i1 %cf to i32
  %s = add i32 %a, %b
  %r = add i32 %s, %ci
  ret i32 %r
}
