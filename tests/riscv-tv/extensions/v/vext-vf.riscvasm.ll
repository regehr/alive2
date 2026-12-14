; vzext.vf2, vzext.vf4, vsext.vf2, and vsext.vf8 extend elements of 1/2,
; 1/4, and 1/8 of SEW
define void @test(ptr %dst, ptr %pa) {
  %a = load <2 x i8>, ptr %pa, align 1
  %h = sext <2 x i8> %a to <2 x i16>
  %z2 = zext <2 x i16> %h to <2 x i32>
  store <2 x i32> %z2, ptr %dst, align 4
  %z4 = zext <2 x i8> %a to <2 x i32>
  %p1 = getelementptr i8, ptr %dst, i64 8
  store <2 x i32> %z4, ptr %p1, align 4
  %s2 = sext <2 x i16> %h to <2 x i32>
  %p2 = getelementptr i8, ptr %dst, i64 16
  store <2 x i32> %s2, ptr %p2, align 4
  %s8 = sext <2 x i8> %a to <2 x i64>
  %p3 = getelementptr i8, ptr %dst, i64 24
  store <2 x i64> %s8, ptr %p3, align 8
  ret void
}
