define <2 x i64> @f(ptr %p, i32 %i) {
  %ie = sext i32 %i to i64
  %q = getelementptr <2 x i64>, ptr %p, i64 %ie
  %v = load <2 x i64>, ptr %q, align 1
  ret <2 x i64> %v
}
