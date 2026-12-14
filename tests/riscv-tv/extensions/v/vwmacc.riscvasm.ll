; widening multiply-adds: vwmaccu is unsigned, vwmacc signed, and vwmaccsu
; treats vs1 or rs1 as signed and vs2 as unsigned
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x, ptr %pw) {
  %w = load <2 x i32>, ptr %pw, align 4
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_1 = zext <2 x i16> %b to <2 x i32>
  %t0_2 = zext <2 x i16> %a to <2 x i32>
  %t0_3 = mul <2 x i32> %t0_1, %t0_2
  %r0 = add <2 x i32> %t0_3, %w
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i32> %r0, ptr %p0, align 4
  %t1_1 = zext <2 x i16> %xs to <2 x i32>
  %t1_2 = zext <2 x i16> %a to <2 x i32>
  %t1_3 = mul <2 x i32> %t1_1, %t1_2
  %r1 = add <2 x i32> %t1_3, %w
  %p1 = getelementptr i8, ptr %dst, i64 8
  store <2 x i32> %r1, ptr %p1, align 4
  %t2_1 = sext <2 x i16> %b to <2 x i32>
  %t2_2 = sext <2 x i16> %a to <2 x i32>
  %t2_3 = mul <2 x i32> %t2_1, %t2_2
  %r2 = add <2 x i32> %t2_3, %w
  %p2 = getelementptr i8, ptr %dst, i64 16
  store <2 x i32> %r2, ptr %p2, align 4
  %t3_1 = sext <2 x i16> %xs to <2 x i32>
  %t3_2 = sext <2 x i16> %a to <2 x i32>
  %t3_3 = mul <2 x i32> %t3_1, %t3_2
  %r3 = add <2 x i32> %t3_3, %w
  %p3 = getelementptr i8, ptr %dst, i64 24
  store <2 x i32> %r3, ptr %p3, align 4
  %t4_1 = sext <2 x i16> %b to <2 x i32>
  %t4_2 = zext <2 x i16> %a to <2 x i32>
  %t4_3 = mul <2 x i32> %t4_1, %t4_2
  %r4 = add <2 x i32> %t4_3, %w
  %p4 = getelementptr i8, ptr %dst, i64 32
  store <2 x i32> %r4, ptr %p4, align 4
  %t5_1 = sext <2 x i16> %xs to <2 x i32>
  %t5_2 = zext <2 x i16> %a to <2 x i32>
  %t5_3 = mul <2 x i32> %t5_1, %t5_2
  %r5 = add <2 x i32> %t5_3, %w
  %p5 = getelementptr i8, ptr %dst, i64 40
  store <2 x i32> %r5, ptr %p5, align 4
  ret void
}
