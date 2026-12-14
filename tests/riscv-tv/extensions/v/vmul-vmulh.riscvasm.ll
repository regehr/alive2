; vmul.vx returns the low half of the product and vmulh, vmulhu, and
; vmulhsu the high half, with vs2 and the other operand treated as
; signed/signed, unsigned/unsigned, and signed/unsigned
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %r0 = mul <2 x i16> %a, %xs
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = sext <2 x i16> %a to <2 x i32>
  %t1_2 = sext <2 x i16> %b to <2 x i32>
  %t1_3 = mul <2 x i32> %t1_1, %t1_2
  %t1_4 = lshr <2 x i32> %t1_3, splat (i32 16)
  %r1 = trunc <2 x i32> %t1_4 to <2 x i16>
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_1 = sext <2 x i16> %a to <2 x i32>
  %t2_2 = sext <2 x i16> %xs to <2 x i32>
  %t2_3 = mul <2 x i32> %t2_1, %t2_2
  %t2_4 = lshr <2 x i32> %t2_3, splat (i32 16)
  %r2 = trunc <2 x i32> %t2_4 to <2 x i16>
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_1 = zext <2 x i16> %a to <2 x i32>
  %t3_2 = zext <2 x i16> %b to <2 x i32>
  %t3_3 = mul <2 x i32> %t3_1, %t3_2
  %t3_4 = lshr <2 x i32> %t3_3, splat (i32 16)
  %r3 = trunc <2 x i32> %t3_4 to <2 x i16>
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  %t4_1 = zext <2 x i16> %a to <2 x i32>
  %t4_2 = zext <2 x i16> %xs to <2 x i32>
  %t4_3 = mul <2 x i32> %t4_1, %t4_2
  %t4_4 = lshr <2 x i32> %t4_3, splat (i32 16)
  %r4 = trunc <2 x i32> %t4_4 to <2 x i16>
  %p4 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r4, ptr %p4, align 2
  %t5_1 = sext <2 x i16> %a to <2 x i32>
  %t5_2 = zext <2 x i16> %b to <2 x i32>
  %t5_3 = mul <2 x i32> %t5_1, %t5_2
  %t5_4 = lshr <2 x i32> %t5_3, splat (i32 16)
  %r5 = trunc <2 x i32> %t5_4 to <2 x i16>
  %p5 = getelementptr i8, ptr %dst, i64 20
  store <2 x i16> %r5, ptr %p5, align 2
  ret void
}
