; the asm also reads the bytes before %q
define <1 x i64> @f(ptr dereferenceable(16) %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <1 x i64>, ptr %q, align 1
  ret <1 x i64> %v
}
