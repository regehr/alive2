; vsaddu.vx, vsadd.vx, and vssubu.vx saturate
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %xt = trunc i64 %x to i16
  %xi = insertelement <2 x i16> poison, i16 %xt, i64 0
  %xs = shufflevector <2 x i16> %xi, <2 x i16> poison, <2 x i32> zeroinitializer
  %r0 = call <2 x i16> @llvm.uadd.sat.v2i16(<2 x i16> %a, <2 x i16> %xs)
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %r1 = call <2 x i16> @llvm.sadd.sat.v2i16(<2 x i16> %a, <2 x i16> %xs)
  %p1 = getelementptr i8, ptr %dst, i64 4
  store <2 x i16> %r1, ptr %p1, align 2
  %r2 = call <2 x i16> @llvm.usub.sat.v2i16(<2 x i16> %a, <2 x i16> %xs)
  %p2 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r2, ptr %p2, align 2
  ret void
}
