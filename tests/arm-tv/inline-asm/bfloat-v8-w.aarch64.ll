define <8 x bfloat> @f(<8 x bfloat> %a) {
  %r = call <8 x bfloat> asm "ext $0.16b, $1.16b, $1.16b, #2", "=w,w"(<8 x bfloat> %a)
  ret <8 x bfloat> %r
}
