; fmov h0, x0 keeps the low 16 bits of x0 and zeroes the rest of v0
define i64 @f(i64 %a) {
  %r = and i64 %a, 65535
  ret i64 %r
}
