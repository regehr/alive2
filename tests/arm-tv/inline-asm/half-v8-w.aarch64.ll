define <8 x half> @f(<8 x half> %a) {
  %r = call <8 x half> asm "ext $0.16b, $1.16b, $1.16b, #2", "=w,w"(<8 x half> %a)
  ret <8 x half> %r
}
