; the asm also reads the bytes before %q
define <4 x i16> @f(ptr dereferenceable(16) %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <4 x i16>, ptr %q, align 1
  ret <4 x i16> %v
}
