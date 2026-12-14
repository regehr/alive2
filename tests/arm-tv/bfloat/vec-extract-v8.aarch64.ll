define bfloat @f(<8 x bfloat> %a) {
  %r = extractelement <8 x bfloat> %a, i32 1
  ret bfloat %r
}
