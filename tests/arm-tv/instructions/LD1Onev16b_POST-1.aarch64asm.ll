define <16 x i8> @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <16 x i8>, ptr %q, align 1
  ret <16 x i8> %v
}
