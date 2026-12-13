define <4 x i16> @f(ptr %p) {
  %v = load <4 x i16>, ptr %p, align 1
  ret <4 x i16> %v
}
