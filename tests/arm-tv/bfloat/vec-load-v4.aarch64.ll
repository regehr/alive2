define <4 x bfloat> @f(ptr %p) {
  %r = load <4 x bfloat>, ptr %p
  ret <4 x bfloat> %r
}
