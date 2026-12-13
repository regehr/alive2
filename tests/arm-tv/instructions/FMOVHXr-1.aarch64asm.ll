; fmov x0, h0 zero-extends the 16 bits of h0
define i64 @f(i64 %a) {
  %r = and i64 %a, 65535
  ret i64 %r
}
