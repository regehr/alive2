; st4 from lane 1, post-indexed by a register; then v3 is stored through
; the updated base
define void @f(<2 x i64> %a, <2 x i64> %b, <2 x i64> %c, <2 x i64> %d, ptr %p, i64 %n) {
  %x0 = extractelement <2 x i64> %a, i64 1
  %x1 = extractelement <2 x i64> %b, i64 1
  %x2 = extractelement <2 x i64> %c, i64 1
  %x3 = extractelement <2 x i64> %d, i64 1
  store i64 %x0, ptr %p
  %p1 = getelementptr i8, ptr %p, i64 8
  store i64 %x1, ptr %p1
  %p2 = getelementptr i8, ptr %p, i64 16
  store i64 %x2, ptr %p2
  %p3 = getelementptr i8, ptr %p, i64 24
  store i64 %x3, ptr %p3
  %pn = getelementptr i8, ptr %p, i64 %n
  store <2 x i64> %d, ptr %pn, align 1
  ret void
}
