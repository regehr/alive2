; vor and vxor in their .vv, .vx, and .vi forms; the 5-bit immediate is
; sign-extended
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %r0 = or <2 x i16> %a, %b
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %r1 = or <2 x i16> %a, %xs
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %r2 = or <2 x i16> %a, splat (i16 -3)
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %r3 = xor <2 x i16> %a, %xs
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  %r4 = xor <2 x i16> %a, splat (i16 7)
  %p4 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r4, ptr %p4, align 2
  %r5 = and <2 x i16> %a, splat (i16 -16)
  %p5 = getelementptr i8, ptr %dst, i64 20
  store <2 x i16> %r5, ptr %p5, align 2
  ret void
}
