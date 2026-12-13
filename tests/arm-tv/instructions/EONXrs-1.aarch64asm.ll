define i64 @f(i64 %a, i64 %b) {
  %n = xor i64 %b, -1
  %r = xor i64 %a, %n
  ret i64 %r
}
