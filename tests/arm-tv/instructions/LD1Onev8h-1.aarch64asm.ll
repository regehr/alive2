define <8 x i16> @f(ptr %p) {
  %v = load <8 x i16>, ptr %p, align 1
  ret <8 x i16> %v
}
