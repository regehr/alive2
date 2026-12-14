; vector shifts use only the low log2(SEW) bits of the shift amount
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_ = and <2 x i16> %b, splat (i16 15)
  %r0 = shl <2 x i16> %a, %t0_
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %r1 = shl <2 x i16> %a, splat (i16 15)
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_ = and <2 x i16> %b, splat (i16 15)
  %r2 = lshr <2 x i16> %a, %t2_
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_ = and <2 x i16> %xs, splat (i16 15)
  %r3 = lshr <2 x i16> %a, %t3_
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  %t4_ = and <2 x i16> %b, splat (i16 15)
  %r4 = ashr <2 x i16> %a, %t4_
  %p4 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r4, ptr %p4, align 2
  %t5_ = and <2 x i16> %xs, splat (i16 15)
  %r5 = ashr <2 x i16> %a, %t5_
  %p5 = getelementptr i8, ptr %dst, i64 20
  store <2 x i16> %r5, ptr %p5, align 2
  %r6 = ashr <2 x i16> %a, splat (i16 3)
  %p6 = getelementptr i8, ptr %dst, i64 24
  store <2 x i16> %r6, ptr %p6, align 2
  ret void
}
