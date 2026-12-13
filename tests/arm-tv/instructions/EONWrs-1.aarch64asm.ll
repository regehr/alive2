define i32 @f(i32 %a, i32 %b) {
  %s = shl i32 %b, 3
  %n = xor i32 %s, -1
  %r = xor i32 %a, %n
  ret i32 %r
}
