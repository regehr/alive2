; the mask-register logical instructions
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_1 = icmp slt <2 x i16> %a, %b
  %t0_2 = icmp eq <2 x i16> %a, %xs
  %t0_0 = and <2 x i1> %t0_1, %t0_2
  %t0_3 = xor <2 x i1> %t0_0, splat (i1 true)
  %r0 = zext <2 x i1> %t0_3 to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = icmp slt <2 x i16> %a, %b
  %t1_2 = icmp eq <2 x i16> %a, %xs
  %t1_3 = or <2 x i1> %t1_1, %t1_2
  %r1 = zext <2 x i1> %t1_3 to <2 x i16>
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_1 = icmp slt <2 x i16> %a, %b
  %t2_2 = icmp eq <2 x i16> %a, %xs
  %t2_0 = or <2 x i1> %t2_1, %t2_2
  %t2_3 = xor <2 x i1> %t2_0, splat (i1 true)
  %r2 = zext <2 x i1> %t2_3 to <2 x i16>
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_1 = icmp slt <2 x i16> %a, %b
  %t3_2 = icmp eq <2 x i16> %a, %xs
  %t3_0 = xor <2 x i1> %t3_2, splat (i1 true)
  %t3_3 = or <2 x i1> %t3_1, %t3_0
  %r3 = zext <2 x i1> %t3_3 to <2 x i16>
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  %t4_1 = icmp slt <2 x i16> %a, %b
  %t4_2 = icmp eq <2 x i16> %a, %xs
  %t4_0 = xor <2 x i1> %t4_1, %t4_2
  %t4_3 = xor <2 x i1> %t4_0, splat (i1 true)
  %r4 = zext <2 x i1> %t4_3 to <2 x i16>
  %p4 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r4, ptr %p4, align 2
  ret void
}
