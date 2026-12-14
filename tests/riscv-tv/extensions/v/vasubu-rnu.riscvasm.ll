; with vxrm = rnu, vasubu.vv rounds the halved difference half up
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i16>, ptr %pa, align 2
  %b = load <2 x i16>, ptr %pb, align 2
  %t0_1 = zext <2 x i16> %a to <2 x i32>
  %t0_2 = zext <2 x i16> %b to <2 x i32>
  %t0_3 = sub <2 x i32> %t0_1, %t0_2
  %t0_4 = lshr <2 x i32> %t0_3, splat (i32 1)
  %t0_5 = and <2 x i32> %t0_3, splat (i32 1)
  %t0_6 = add <2 x i32> %t0_4, %t0_5
  %r0 = trunc <2 x i32> %t0_6 to <2 x i16>
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i16> %r0, ptr %p0, align 2
  ret void
}
