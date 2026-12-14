; with vxrm = rdn (truncate), vnclipu and vnclip shift the 2*SEW-wide vs2
; right and saturate the result to SEW bits
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x, ptr %pw) {
  %w = load <2 x i32>, ptr %pw, align 4
  %a = load <2 x i16>, ptr %pa, align 2
  %xwt = trunc i64 %x to i32
  %xwi = insertelement <2 x i32> poison, i32 %xwt, i64 0
  %xw = shufflevector <2 x i32> %xwi, <2 x i32> poison, <2 x i32> zeroinitializer
  %t0_0 = zext <2 x i16> %a to <2 x i32>
  %t0_1 = and <2 x i32> %t0_0, splat (i32 31)
  %t0_2 = lshr <2 x i32> %w, %t0_1
  %t0_4 = call <2 x i32> @llvm.umin.v2i32(<2 x i32> %t0_2, <2 x i32> splat (i32 65535))
  %r0 = trunc <2 x i32> %t0_4 to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = and <2 x i32> %xw, splat (i32 31)
  %t1_2 = lshr <2 x i32> %w, %t1_1
  %t1_4 = call <2 x i32> @llvm.umin.v2i32(<2 x i32> %t1_2, <2 x i32> splat (i32 65535))
  %r1 = trunc <2 x i32> %t1_4 to <2 x i16>
  %p1 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r1, ptr %p1, align 2
  %t2_0 = zext <2 x i16> %a to <2 x i32>
  %t2_1 = and <2 x i32> %t2_0, splat (i32 31)
  %t2_2 = ashr <2 x i32> %w, %t2_1
  %t2_3 = call <2 x i32> @llvm.smin.v2i32(<2 x i32> %t2_2, <2 x i32> splat (i32 32767))
  %t2_4 = call <2 x i32> @llvm.smax.v2i32(<2 x i32> %t2_3, <2 x i32> splat (i32 -32768))
  %r2 = trunc <2 x i32> %t2_4 to <2 x i16>
  %p2 = getelementptr i8, ptr %dst, i64 16
  store <2 x i16> %r2, ptr %p2, align 2
  ret void
}
