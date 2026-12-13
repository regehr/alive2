define <1 x i64> @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <1 x i64>, ptr %q, align 1
  ret <1 x i64> %v
}
