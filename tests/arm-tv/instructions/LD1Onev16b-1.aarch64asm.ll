define <16 x i8> @f(ptr %p) {
  %v = load <16 x i8>, ptr %p, align 1
  ret <16 x i8> %v
}
