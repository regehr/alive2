; the asm also reads the bytes before %q
define <16 x i8> @f(ptr dereferenceable(32) %p) {
  %q = getelementptr i8, ptr %p, i64 16
  %v = load <16 x i8>, ptr %q, align 1
  ret <16 x i8> %v
}
