define <4 x i32> @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <4 x i32>, ptr %q, align 1
  ret <4 x i32> %v
}
