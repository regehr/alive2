; TEST-ARGS: --single-vscale=2
; whole-register loads of one and two registers with each element width:
; none of them depends on vtype or vl
define void @test(ptr %dst, ptr %src) {
  %v0 = load <16 x i8>, ptr %src, align 2
  %v1 = load <16 x i8>, ptr %src, align 8
  %v2 = load <32 x i8>, ptr %src, align 2
  %v3 = load <32 x i8>, ptr %src, align 4
  %v4 = load <32 x i8>, ptr %src, align 8
  %q0 = getelementptr i8, ptr %dst, i64 0
  store <16 x i8> %v0, ptr %q0, align 1
  %q1 = getelementptr i8, ptr %dst, i64 16
  store <16 x i8> %v1, ptr %q1, align 1
  %q2 = getelementptr i8, ptr %dst, i64 32
  store <32 x i8> %v2, ptr %q2, align 1
  %q3 = getelementptr i8, ptr %dst, i64 64
  store <32 x i8> %v3, ptr %q3, align 1
  %q4 = getelementptr i8, ptr %dst, i64 96
  store <32 x i8> %v4, ptr %q4, align 1
  ret void
}
