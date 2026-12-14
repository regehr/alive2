; with vxrm = rdn (truncate), vasubu.vv halves the difference computed
; in SEW + 1 bits, and vssrl shifts right logically by the low log2(SEW)
; bits of the amount
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_1 = zext <2 x i16> %a to <2 x i32>
  %t0_2 = zext <2 x i16> %b to <2 x i32>
  %t0_3 = sub <2 x i32> %t0_1, %t0_2
  %t0_4 = lshr <2 x i32> %t0_3, splat (i32 1)
  %r0 = trunc <2 x i32> %t0_4 to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = and <2 x i16> %b, splat (i16 15)
  %r1 = lshr <2 x i16> %a, %t1_1
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_1 = and <2 x i16> %xs, splat (i16 15)
  %r2 = lshr <2 x i16> %a, %t2_1
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  ret void
}
