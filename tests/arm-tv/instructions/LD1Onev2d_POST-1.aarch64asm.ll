; the asm also reads the bytes before %q
define <2 x i64> @f(ptr dereferenceable(32) %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <2 x i64>, ptr %q, align 1
  ret <2 x i64> %v
}
