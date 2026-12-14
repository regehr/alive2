define bfloat @f(<4 x bfloat> %a) "target-features"="+zvfbfmin" {
  %r = extractelement <4 x bfloat> %a, i32 2
  ret bfloat %r
}
