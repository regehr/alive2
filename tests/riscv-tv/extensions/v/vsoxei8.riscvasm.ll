; an ordered indexed store with 8-bit byte offsets; when two
; offsets are equal, the later element wins
define void @test(ptr %base, ptr %src, ptr %pidx) {
  %idx = load <2 x i8>, ptr %pidx, align 1
  %v = load <2 x i16>, ptr %src, align 2
  %o0 = extractelement <2 x i8> %idx, i64 0
  %z0 = zext i8 %o0 to i64
  %q0 = getelementptr i8, ptr %base, i64 %z0
  %e0 = extractelement <2 x i16> %v, i64 0
  store i16 %e0, ptr %q0, align 2
  %o1 = extractelement <2 x i8> %idx, i64 1
  %z1 = zext i8 %o1 to i64
  %q1 = getelementptr i8, ptr %base, i64 %z1
  %e1 = extractelement <2 x i16> %v, i64 1
  store i16 %e1, ptr %q1, align 2
  ret void
}
