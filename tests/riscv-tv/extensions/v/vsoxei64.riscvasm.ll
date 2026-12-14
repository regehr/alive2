; an ordered indexed store with 64-bit byte offsets; when two
; offsets are equal, the later element wins
define void @test(ptr %base, ptr %src, ptr %pidx) {
  %idx = load <2 x i64>, ptr %pidx, align 8
  %v = load <2 x i16>, ptr %src, align 2
  %o0 = extractelement <2 x i64> %idx, i64 0
  %q0 = getelementptr i8, ptr %base, i64 %o0
  %e0 = extractelement <2 x i16> %v, i64 0
  store i16 %e0, ptr %q0, align 2
  %o1 = extractelement <2 x i64> %idx, i64 1
  %q1 = getelementptr i8, ptr %base, i64 %o1
  %e1 = extractelement <2 x i16> %v, i64 1
  store i16 %e1, ptr %q1, align 2
  ret void
}
