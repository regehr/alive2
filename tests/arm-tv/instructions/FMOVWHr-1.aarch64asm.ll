; fmov h0, w0 keeps the low 16 bits of w0 and zeroes the rest of v0
define i32 @f(i32 %a) {
  %r = and i32 %a, 65535
  ret i32 %r
}
