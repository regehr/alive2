; vmsof.m keeps only the first set bit of the source mask
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %t0_1 = icmp slt <2 x i16> %a, %b
  %t0_2 = extractelement <2 x i1> %t0_1, i64 0
  %t0_3 = extractelement <2 x i1> %t0_1, i64 1
  %t0_4 = xor i1 %t0_2, true
  %t0_5 = and i1 %t0_3, %t0_4
  %t0_6 = insertelement <2 x i1> %t0_1, i1 %t0_5, i64 1
  %r0 = zext <2 x i1> %t0_6 to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  ret void
}
