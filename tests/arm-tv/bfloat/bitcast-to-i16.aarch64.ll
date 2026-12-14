define i16 @f(bfloat %a) {
  %r = bitcast bfloat %a to i16
  ret i16 %r
}
