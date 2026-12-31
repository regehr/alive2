; TEST-ARGS: --single-vscale=2
; a whole-register load of eight registers
define void @test(ptr %dst, ptr %src) {
  %v0 = load <128 x i8>, ptr %src, align 2
  %q0 = getelementptr i8, ptr %dst, i64 0
  store <128 x i8> %v0, ptr %q0, align 1
  ret void
}
