define i16 @f(half %a) {
  %r = bitcast half %a to i16
  ret i16 %r
}
