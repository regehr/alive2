define bfloat @f(<4 x bfloat> %a) {
  %r = extractelement <4 x bfloat> %a, i32 1
  ret bfloat %r
}
