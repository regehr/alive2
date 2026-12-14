; vsbc subtracts the v0 borrow-in
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %cin = icmp slt <2 x i16> %a, %b
  %cinz = zext <2 x i1> %cin to <2 x i16>
  %cinw = zext <2 x i1> %cin to <2 x i32>
  %t0_1 = sub <2 x i16> %a, %b
  %r0 = sub <2 x i16> %t0_1, %cinz
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = sub <2 x i16> %a, %xs
  %r1 = sub <2 x i16> %t1_1, %cinz
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  ret void
}
