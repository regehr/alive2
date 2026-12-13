define <2 x i64> @f(ptr %p) {
  %v = load <2 x i64>, ptr %p, align 1
  ret <2 x i64> %v
}
