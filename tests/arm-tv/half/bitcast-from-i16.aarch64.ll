define half @f(i16 %a) {
  %r = bitcast i16 %a to half
  ret half %r
}
