define <2 x i64> @f(ptr %p, i64 %i) {
  %q = getelementptr <2 x i64>, ptr %p, i64 %i
  %v = load <2 x i64>, ptr %q, align 1
  ret <2 x i64> %v
}
