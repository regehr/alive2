define i32 @f(i32 %a, i32 %b, i32 %c, i32 %d) {
  %cf = icmp uge i32 %c, %d
  %ci = zext i1 %cf to i64
  %a6 = zext i32 %a to i64
  %b6 = zext i32 %b to i64
  %s = add i64 %a6, %b6
  %s2 = add i64 %s, %ci
  %co = icmp uge i64 %s2, 4294967296
  %r = zext i1 %co to i32
  ret i32 %r
}
