; an ordered indexed segment load deinterleaves the segment at base +
; index[i] into v8[i] and v9[i]
define void @test(ptr %dst, ptr %base, ptr %pidx) {
  %idx = load <2 x i16>, ptr %pidx, align 2
  %o0 = extractelement <2 x i16> %idx, i64 0
  %o1 = extractelement <2 x i16> %idx, i64 1
  %z0 = zext i16 %o0 to i64
  %z1 = zext i16 %o1 to i64
  %seg0 = getelementptr i8, ptr %base, i64 %z0
  %seg1 = getelementptr i8, ptr %base, i64 %z1
  %f0e0 = load i16, ptr %seg0, align 2
  %h0 = getelementptr i8, ptr %seg0, i64 2
  %f1e0 = load i16, ptr %h0, align 2
  %f0e1 = load i16, ptr %seg1, align 2
  %h1 = getelementptr i8, ptr %seg1, i64 2
  %f1e1 = load i16, ptr %h1, align 2
  store i16 %f0e0, ptr %dst, align 2
  %d1 = getelementptr i8, ptr %dst, i64 2
  store i16 %f0e1, ptr %d1, align 2
  %d2 = getelementptr i8, ptr %dst, i64 4
  store i16 %f1e0, ptr %d2, align 2
  %d3 = getelementptr i8, ptr %dst, i64 6
  store i16 %f1e1, ptr %d3, align 2
  ret void
}
