define <4 x bfloat> @f(<4 x bfloat> %a) {
  %r = call <4 x bfloat> asm "mov $0.8b, $1.8b", "=w,w"(<4 x bfloat> %a)
  ret <4 x bfloat> %r
}
