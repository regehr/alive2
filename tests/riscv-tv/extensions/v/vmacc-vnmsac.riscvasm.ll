; vmacc computes vd + vs1 * vs2 and vnmsac vd - vs1 * vs2
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_1 = mul <2 x i16> %a, %a
  %r0 = add <2 x i16> %t0_1, %b
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = mul <2 x i16> %xs, %a
  %r1 = add <2 x i16> %t1_1, %b
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_1 = mul <2 x i16> %a, %a
  %r2 = sub <2 x i16> %b, %t2_1
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_1 = mul <2 x i16> %xs, %a
  %r3 = sub <2 x i16> %b, %t3_1
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  ret void
}
