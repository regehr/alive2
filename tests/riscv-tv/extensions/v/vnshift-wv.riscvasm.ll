; vnsrl.wv and vnsra.wv narrow a 2*SEW-wide vs2 after shifting it by the
; low log2(2*SEW) bits of vs1
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x, ptr %pw) {
  %w = load <2 x i32>, ptr %pw, align 4
  %a = load <2 x i16>, ptr %pa, align 2
  %t0_1 = zext <2 x i16> %a to <2 x i32>
  %t0_2 = and <2 x i32> %t0_1, splat (i32 31)
  %t0_3 = lshr <2 x i32> %w, %t0_2
  %r0 = trunc <2 x i32> %t0_3 to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  %t1_1 = zext <2 x i16> %a to <2 x i32>
  %t1_2 = and <2 x i32> %t1_1, splat (i32 31)
  %t1_3 = ashr <2 x i32> %w, %t1_2
  %r1 = trunc <2 x i32> %t1_3 to <2 x i16>
  %p1 = getelementptr i8, ptr %dst, i64 8
  store <2 x i16> %r1, ptr %p1, align 2
  ret void
}
