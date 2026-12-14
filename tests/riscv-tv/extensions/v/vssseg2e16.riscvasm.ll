; a strided segment store: segment i, holding field 0 from v8 and field 1
; from v9, goes to base + i * stride
define void @test(ptr %dst, ptr %src) {
  %f0e0 = load i16, ptr %src, align 2
  %s1 = getelementptr i8, ptr %src, i64 2
  %f0e1 = load i16, ptr %s1, align 2
  %s2 = getelementptr i8, ptr %src, i64 4
  %f1e0 = load i16, ptr %s2, align 2
  %s3 = getelementptr i8, ptr %src, i64 6
  %f1e1 = load i16, ptr %s3, align 2
  %seg1 = getelementptr i8, ptr %dst, i64 8
  store i16 %f0e0, ptr %dst, align 2
  %g0 = getelementptr i8, ptr %dst, i64 2
  store i16 %f1e0, ptr %g0, align 2
  store i16 %f0e1, ptr %seg1, align 2
  %g1 = getelementptr i8, ptr %seg1, i64 2
  store i16 %f1e1, ptr %g1, align 2
  ret void
}
