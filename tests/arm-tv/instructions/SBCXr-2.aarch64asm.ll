; sbc subtracts the inverted carry: a - b - (c <u d)
define i64 @f(i64 %a, i64 %b, i64 %c, i64 %d) {
  %borrow = icmp ult i64 %c, %d
  %bz = zext i1 %borrow to i64
  %s = sub i64 %a, %b
  %r = sub i64 %s, %bz
  ret i64 %r
}
