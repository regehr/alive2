; an unordered indexed load with 16-bit indices, which are zero-extended byte offsets
define void @test(ptr %dst, ptr %base, ptr %pi) {
  %idx = load <2 x i16>, ptr %pi, align 2
  %o0_0 = extractelement <2 x i16> %idx, i64 0
  %z0_0 = zext i16 %o0_0 to i64
  %q0_0 = getelementptr i8, ptr %base, i64 %z0_0
  %e0_0 = load i16, ptr %q0_0, align 2
  %o0_1 = extractelement <2 x i16> %idx, i64 1
  %z0_1 = zext i16 %o0_1 to i64
  %q0_1 = getelementptr i8, ptr %base, i64 %z0_1
  %e0_1 = load i16, ptr %q0_1, align 2
  %d0_0 = getelementptr i8, ptr %dst, i64 0
  store i16 %e0_0, ptr %d0_0, align 2
  %d0_1 = getelementptr i8, ptr %dst, i64 2
  store i16 %e0_1, ptr %d0_1, align 2
  ret void
}
