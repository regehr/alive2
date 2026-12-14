; flh and fsh move a half between memory and an FP register; feq.h is a
; quiet equality comparison, and fround.h with rtz rounds toward zero
define i64 @test(ptr %p, ptr %q, half %a) {
  %v = load half, ptr %p, align 2
  %t = call half @llvm.trunc.f16(half %v)
  store half %t, ptr %q, align 2
  %c = fcmp oeq half %v, %a
  %r = zext i1 %c to i64
  ret i64 %r
}
