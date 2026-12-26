; the asm also reads the bytes before %q
define <2 x i32> @f(ptr dereferenceable(16) %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <2 x i32>, ptr %q, align 1
  ret <2 x i32> %v
}
