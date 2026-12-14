; integer compares against a scalar; vmsgt and vmsgtu exist only in .vx
; and .vi forms
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %t0_ = icmp eq <2 x i16> %a, %xs
  %r0 = zext <2 x i1> %t0_ to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_ = icmp ne <2 x i16> %a, %xs
  %r1 = zext <2 x i1> %t1_ to <2 x i16>
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_ = icmp slt <2 x i16> %a, %xs
  %r2 = zext <2 x i1> %t2_ to <2 x i16>
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  %t3_ = icmp ult <2 x i16> %a, %xs
  %r3 = zext <2 x i1> %t3_ to <2 x i16>
  %p3 = getelementptr i8, ptr %dst, i64 12
  store <2 x i16> %r3, ptr %p3, align 2
  ret void
}
