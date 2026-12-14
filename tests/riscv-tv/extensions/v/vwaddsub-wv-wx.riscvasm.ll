; widening adds and a subtract whose vs2 is already 2*SEW wide
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x, ptr %pw) {
  %w = load <2 x i32>, ptr %pw, align 4
  %a = load <2 x i16>, ptr %pa, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_2 = zext <2 x i16> %xs to <2 x i32>
  %r0 = add <2 x i32> %w, %t0_2
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i32> %r0, ptr %p0, align 4
  %t1_2 = sext <2 x i16> %a to <2 x i32>
  %r1 = add <2 x i32> %w, %t1_2
  %p1 = getelementptr i8, ptr %dst, i64 8
  store <2 x i32> %r1, ptr %p1, align 4
  %t2_2 = zext <2 x i16> %a to <2 x i32>
  %r2 = sub <2 x i32> %w, %t2_2
  %p2 = getelementptr i8, ptr %dst, i64 16
  store <2 x i32> %r2, ptr %p2, align 4
  ret void
}
