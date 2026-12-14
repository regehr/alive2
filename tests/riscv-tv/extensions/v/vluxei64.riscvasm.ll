; an unordered indexed load with 64-bit indices, which are byte offsets
define void @test(ptr %dst, ptr %base, ptr %pi) {
  %idx = load <2 x i64>, ptr %pi, align 8
  %o0_0 = extractelement <2 x i64> %idx, i64 0
  %q0_0 = getelementptr i8, ptr %base, i64 %o0_0
  %e0_0 = load i16, ptr %q0_0, align 2
  %o0_1 = extractelement <2 x i64> %idx, i64 1
  %q0_1 = getelementptr i8, ptr %base, i64 %o0_1
  %e0_1 = load i16, ptr %q0_1, align 2
  %d0_0 = getelementptr i8, ptr %dst, i64 0
  store i16 %e0_0, ptr %d0_0, align 2
  %d0_1 = getelementptr i8, ptr %dst, i64 2
  store i16 %e0_1, ptr %d0_1, align 2
  ret void
}
