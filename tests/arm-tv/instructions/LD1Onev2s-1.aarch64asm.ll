define <2 x i32> @f(ptr %p) {
  %v = load <2 x i32>, ptr %p, align 1
  ret <2 x i32> %v
}
