; vmadc with a carry-in writes the carry out of vs2 + vs1 + v0; vmsbc.vv
; and vmsbc.vx have no borrow-in and write the borrow out of vs2 - vs1
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %cin = icmp slt <2 x i16> %a, %b
  %cinz = zext <2 x i1> %cin to <2 x i16>
  %cinw = zext <2 x i1> %cin to <2 x i32>
  %t0_1 = zext <2 x i16> %a to <2 x i32>
  %t0_2 = zext <2 x i16> %b to <2 x i32>
  %t0_3 = add <2 x i32> %t0_1, %t0_2
  %t0_4 = add <2 x i32> %t0_3, %cinw
  %t0_5 = lshr <2 x i32> %t0_4, splat (i32 16)
  %t0_6 = trunc <2 x i32> %t0_5 to <2 x i16>
  %r0 = and <2 x i16> %t0_6, splat (i16 1)
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = zext <2 x i16> %a to <2 x i32>
  %t1_2 = zext <2 x i16> %xs to <2 x i32>
  %t1_3 = add <2 x i32> %t1_1, %t1_2
  %t1_4 = add <2 x i32> %t1_3, %cinw
  %t1_5 = lshr <2 x i32> %t1_4, splat (i32 16)
  %t1_6 = trunc <2 x i32> %t1_5 to <2 x i16>
  %r1 = and <2 x i16> %t1_6, splat (i16 1)
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_1 = zext <2 x i16> %a to <2 x i32>
  %t2_2 = zext <2 x i16> splat (i16 -7) to <2 x i32>
  %t2_3 = add <2 x i32> %t2_1, %t2_2
  %t2_4 = add <2 x i32> %t2_3, %cinw
  %t2_5 = lshr <2 x i32> %t2_4, splat (i32 16)
  %t2_6 = trunc <2 x i32> %t2_5 to <2 x i16>
  %r2 = and <2 x i16> %t2_6, splat (i16 1)
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_1 = zext <2 x i16> %a to <2 x i32>
  %t3_2 = zext <2 x i16> %b to <2 x i32>
  %t3_3 = sub <2 x i32> %t3_1, %t3_2
  %t3_5 = lshr <2 x i32> %t3_3, splat (i32 16)
  %t3_6 = trunc <2 x i32> %t3_5 to <2 x i16>
  %r3 = and <2 x i16> %t3_6, splat (i16 1)
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  %t4_1 = zext <2 x i16> %a to <2 x i32>
  %t4_2 = zext <2 x i16> %xs to <2 x i32>
  %t4_3 = sub <2 x i32> %t4_1, %t4_2
  %t4_5 = lshr <2 x i32> %t4_3, splat (i32 16)
  %t4_6 = trunc <2 x i32> %t4_5 to <2 x i16>
  %r4 = and <2 x i16> %t4_6, splat (i16 1)
  %p4 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r4, ptr %p4, align 2
  ret void
}
