define <8 x half> @f(ptr %p) {
  %r = load <8 x half>, ptr %p
  ret <8 x half> %r
}
