define <4 x i16> @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <4 x i16>, ptr %q, align 1
  ret <4 x i16> %v
}
