define i64 @f(i64 %a, i64 %b, i64 %c, i64 %d) {
  %cf = icmp uge i64 %c, %d
  %ci = zext i1 %cf to i64
  %s = add i64 %a, %b
  %r = add i64 %s, %ci
  ret i64 %r
}
