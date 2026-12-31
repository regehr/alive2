; TEST-ARGS: --single-vscale=2
; whole-register loads of four registers
define void @test(ptr %dst, ptr %src) {
  %v0 = load <64 x i8>, ptr %src, align 1
  %v1 = load <64 x i8>, ptr %src, align 4
  %v2 = load <64 x i8>, ptr %src, align 8
  %q0 = getelementptr i8, ptr %dst, i64 0
  store <64 x i8> %v0, ptr %q0, align 1
  %q1 = getelementptr i8, ptr %dst, i64 64
  store <64 x i8> %v1, ptr %q1, align 1
  %q2 = getelementptr i8, ptr %dst, i64 128
  store <64 x i8> %v2, ptr %q2, align 1
  ret void
}
