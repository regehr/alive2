define <1 x i64> @f(ptr %p) {
  %q0 = getelementptr i8, ptr %p, i64 0
  %v0 = load <1 x i64>, ptr %q0, align 1
  %q1 = getelementptr i8, ptr %p, i64 8
  %v1 = load <1 x i64>, ptr %q1, align 1
  %s1 = add <1 x i64> %v0, %v1
  ret <1 x i64> %s1
}
