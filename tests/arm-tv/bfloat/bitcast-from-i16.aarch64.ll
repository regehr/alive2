define bfloat @f(i16 %a) {
  %r = bitcast i16 %a to bfloat
  ret bfloat %r
}
