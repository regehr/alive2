; an ordered indexed segment store: segment i goes to base + index[i], and
; when two segments overlap, the later one wins
define void @test(ptr %base, ptr %src, ptr %pidx) {
  %f0e0 = load i16, ptr %src, align 2
  %s1 = getelementptr i8, ptr %src, i64 2
  %f0e1 = load i16, ptr %s1, align 2
  %s2 = getelementptr i8, ptr %src, i64 4
  %f1e0 = load i16, ptr %s2, align 2
  %s3 = getelementptr i8, ptr %src, i64 6
  %f1e1 = load i16, ptr %s3, align 2
  %idx = load <2 x i32>, ptr %pidx, align 4
  %o0 = extractelement <2 x i32> %idx, i64 0
  %o1 = extractelement <2 x i32> %idx, i64 1
  %z0 = zext i32 %o0 to i64
  %z1 = zext i32 %o1 to i64
  %seg0 = getelementptr i8, ptr %base, i64 %z0
  %seg1 = getelementptr i8, ptr %base, i64 %z1
  store i16 %f0e0, ptr %seg0, align 2
  %g0 = getelementptr i8, ptr %seg0, i64 2
  store i16 %f1e0, ptr %g0, align 2
  store i16 %f0e1, ptr %seg1, align 2
  %g1 = getelementptr i8, ptr %seg1, i64 2
  store i16 %f1e1, ptr %g1, align 2
  ret void
}
