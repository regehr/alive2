define <2 x i64> @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <2 x i64>, ptr %q, align 1
  ret <2 x i64> %v
}
