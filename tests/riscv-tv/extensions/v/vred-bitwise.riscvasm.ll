; vredand, vredor, and vredxor fold vs2[0..vl-1] into vs1[0]
define void @test(ptr %dst, ptr %pa, ptr %pb) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %b0 = extractelement <2 x i16> %b, i64 0
  %v0 = call i16 @llvm.vector.reduce.and.v2i16(<2 x i16> %a)
  %r0 = and i16 %v0, %b0
  %p0 = getelementptr i8, ptr %dst, i64 0
  store i16 %r0, ptr %p0, align 2
  %v1 = call i16 @llvm.vector.reduce.or.v2i16(<2 x i16> %a)
  %r1 = or i16 %v1, %b0
  %p1 = getelementptr i8, ptr %dst, i64 2
  store i16 %r1, ptr %p1, align 2
  %v2 = call i16 @llvm.vector.reduce.xor.v2i16(<2 x i16> %a)
  %r2 = xor i16 %v2, %b0
  %p2 = getelementptr i8, ptr %dst, i64 4
  store i16 %r2, ptr %p2, align 2
  ret void
}
