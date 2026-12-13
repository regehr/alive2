define <8 x i8> @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <8 x i8>, ptr %q, align 1
  ret <8 x i8> %v
}
