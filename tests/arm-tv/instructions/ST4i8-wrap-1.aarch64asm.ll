; st4 from one lane of a register list that wraps from v31 to v0
; (v31, v0, v1, v2)
define void @f(<16 x i8> %a, <16 x i8> %b, <16 x i8> %c, <16 x i8> %d, ptr %p) {
  %x0 = extractelement <16 x i8> %a, i64 9
  %x1 = extractelement <16 x i8> %b, i64 9
  %x2 = extractelement <16 x i8> %c, i64 9
  %x3 = extractelement <16 x i8> %d, i64 9
  store i8 %x0, ptr %p
  %p1 = getelementptr i8, ptr %p, i64 1
  store i8 %x1, ptr %p1
  %p2 = getelementptr i8, ptr %p, i64 2
  store i8 %x2, ptr %p2
  %p3 = getelementptr i8, ptr %p, i64 3
  store i8 %x3, ptr %p3
  ret void
}
