; sbc subtracts the inverted carry: a - b - (c <u d)
define i32 @f(i32 %a, i32 %b, i32 %c, i32 %d) {
  %borrow = icmp ult i32 %c, %d
  %bz = zext i1 %borrow to i32
  %s = sub i32 %a, %b
  %r = sub i32 %s, %bz
  ret i32 %r
}
