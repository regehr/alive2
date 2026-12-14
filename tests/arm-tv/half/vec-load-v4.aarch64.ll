define <4 x half> @f(ptr %p) {
  %r = load <4 x half>, ptr %p
  ret <4 x half> %r
}
