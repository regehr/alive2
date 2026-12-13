; fmov w0, h0 zero-extends the 16 bits of h0
define i32 @f(i32 %a) {
  %r = and i32 %a, 65535
  ret i32 %r
}
