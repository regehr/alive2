define <4 x half> @f(<4 x half> %a) {
  %r = call <4 x half> asm "mov $0.8b, $1.8b", "=w,w"(<4 x half> %a)
  ret <4 x half> %r
}
