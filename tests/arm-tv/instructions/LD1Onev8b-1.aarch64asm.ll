define <8 x i8> @f(ptr %p) {
  %v = load <8 x i8>, ptr %p, align 1
  ret <8 x i8> %v
}
