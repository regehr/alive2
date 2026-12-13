define <4 x i32> @f(ptr %p) {
  %v = load <4 x i32>, ptr %p, align 1
  ret <4 x i32> %v
}
