; the asm also reads the bytes before %q
define <8 x i16> @f(ptr dereferenceable(32) %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <8 x i16>, ptr %q, align 1
  ret <8 x i16> %v
}
