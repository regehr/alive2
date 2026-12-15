define bfloat @f(<8 x bfloat> %v) {
  %r = extractelement <8 x bfloat> %v, i64 3
  ret bfloat %r
}
