; st3 from lane 5, post-indexed by the immediate (6 bytes); then v0 is
; stored through the updated base
define void @f(<8 x i16> %a, <8 x i16> %b, <8 x i16> %c, ptr %p) {
  %x = extractelement <8 x i16> %a, i64 5
  %y = extractelement <8 x i16> %b, i64 5
  %z = extractelement <8 x i16> %c, i64 5
  store i16 %x, ptr %p
  %p1 = getelementptr i8, ptr %p, i64 2
  store i16 %y, ptr %p1
  %p2 = getelementptr i8, ptr %p, i64 4
  store i16 %z, ptr %p2
  %p3 = getelementptr i8, ptr %p, i64 6
  store <8 x i16> %a, ptr %p3, align 1
  ret void
}
