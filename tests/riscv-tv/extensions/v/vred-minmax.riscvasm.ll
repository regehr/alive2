; vredmax, vredmin, and vredminu fold vs2[0..vl-1] into vs1[0]
define void @test(ptr %dst, ptr %pa, ptr %pb) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %b0 = extractelement <2 x i16> %b, i64 0
  %v0 = call i16 @llvm.vector.reduce.smax.v2i16(<2 x i16> %a)
  %r0 = call i16 @llvm.smax.i16(i16 %v0, i16 %b0)
  %p0 = getelementptr i8, ptr %dst, i64 0
  store i16 %r0, ptr %p0, align 2
  %v1 = call i16 @llvm.vector.reduce.smin.v2i16(<2 x i16> %a)
  %r1 = call i16 @llvm.smin.i16(i16 %v1, i16 %b0)
  %p1 = getelementptr i8, ptr %dst, i64 2
  store i16 %r1, ptr %p1, align 2
  %v2 = call i16 @llvm.vector.reduce.umin.v2i16(<2 x i16> %a)
  %r2 = call i16 @llvm.umin.i16(i16 %v2, i16 %b0)
  %p2 = getelementptr i8, ptr %dst, i64 4
  store i16 %r2, ptr %p2, align 2
  ret void
}
