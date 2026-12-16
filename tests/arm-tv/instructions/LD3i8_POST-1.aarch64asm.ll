; ld3 to the top byte lane, post-indexed by the immediate (3 bytes); the
; result is stored through the updated base
define void @f(<16 x i8> %a, <16 x i8> %b, <16 x i8> %c, ptr %p) {
  %x = load i8, ptr %p
  %p1 = getelementptr i8, ptr %p, i64 1
  %y = load i8, ptr %p1
  %p2 = getelementptr i8, ptr %p, i64 2
  %z = load i8, ptr %p2
  %a2 = insertelement <16 x i8> %a, i8 %x, i64 15
  %b2 = insertelement <16 x i8> %b, i8 %y, i64 15
  %c2 = insertelement <16 x i8> %c, i8 %z, i64 15
  %t = xor <16 x i8> %a2, %b2
  %r = xor <16 x i8> %t, %c2
  %p3 = getelementptr i8, ptr %p, i64 3
  store <16 x i8> %r, ptr %p3, align 1
  ret void
}
