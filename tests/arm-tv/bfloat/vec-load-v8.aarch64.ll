define <8 x bfloat> @f(ptr %p) {
  %r = load <8 x bfloat>, ptr %p
  ret <8 x bfloat> %r
}
