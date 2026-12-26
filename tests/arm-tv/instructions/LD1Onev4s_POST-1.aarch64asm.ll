; the asm also reads the bytes before %q
define <4 x i32> @f(ptr dereferenceable(32) %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <4 x i32>, ptr %q, align 1
  ret <4 x i32> %v
}
