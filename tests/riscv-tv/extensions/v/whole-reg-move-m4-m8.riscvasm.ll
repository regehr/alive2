; TEST-ARGS: --single-vscale=2
; vmv4r.v and vmv8r.v copy whole register groups, and vs4r.v stores
; four registers
define void @test(ptr %dst, ptr %src) {
  %v0 = load <64 x i8>, ptr %src, align 2
  %v1 = load <128 x i8>, ptr %src, align 4
  %q0 = getelementptr i8, ptr %dst, i64 0
  store <64 x i8> %v0, ptr %q0, align 1
  %q1 = getelementptr i8, ptr %dst, i64 64
  store <128 x i8> %v1, ptr %q1, align 1
  ret void
}
