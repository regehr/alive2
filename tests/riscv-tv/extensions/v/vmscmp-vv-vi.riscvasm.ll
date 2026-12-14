; integer compares of two vectors and against an immediate; the .vi forms
; sign-extend the immediate, even for the unsigned compares
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %t0_ = icmp ult <2 x i16> %a, %b
  %r0 = zext <2 x i1> %t0_ to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_ = icmp sle <2 x i16> %a, %b
  %r1 = zext <2 x i1> %t1_ to <2 x i16>
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_ = icmp ule <2 x i16> %a, %b
  %r2 = zext <2 x i1> %t2_ to <2 x i16>
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_ = icmp sle <2 x i16> %a, splat (i16 -5)
  %r3 = zext <2 x i1> %t3_ to <2 x i16>
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  %t4_ = icmp sgt <2 x i16> %a, splat (i16 4)
  %r4 = zext <2 x i1> %t4_ to <2 x i16>
  %p4 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r4, ptr %p4, align 2
  %t5_ = icmp ugt <2 x i16> %a, splat (i16 -2)
  %r5 = zext <2 x i1> %t5_ to <2 x i16>
  %p5 = getelementptr i8, ptr %dst, i64 20
  store <2 x i16> %r5, ptr %p5, align 2
  ret void
}
