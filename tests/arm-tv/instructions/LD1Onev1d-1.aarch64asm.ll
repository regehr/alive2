define <1 x i64> @f(ptr %p) {
  %v = load <1 x i64>, ptr %p, align 1
  ret <1 x i64> %v
}
