; the asm also reads the bytes before %q
define <8 x i8> @f(ptr dereferenceable(16) %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %v = load <8 x i8>, ptr %q, align 1
  ret <8 x i8> %v
}
