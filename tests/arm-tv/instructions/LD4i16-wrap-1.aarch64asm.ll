; ld4 to one lane of a register list that wraps from v31 to v0
; (v30, v31, v0, v1)
define <8 x i16> @f(<8 x i16> %a, <8 x i16> %b, <8 x i16> %c, <8 x i16> %d, ptr %p) {
  %x0 = load i16, ptr %p
  %p1 = getelementptr i8, ptr %p, i64 2
  %x1 = load i16, ptr %p1
  %p2 = getelementptr i8, ptr %p, i64 4
  %x2 = load i16, ptr %p2
  %p3 = getelementptr i8, ptr %p, i64 6
  %x3 = load i16, ptr %p3
  %a2 = insertelement <8 x i16> %a, i16 %x0, i64 7
  %b2 = insertelement <8 x i16> %b, i16 %x1, i64 7
  %c2 = insertelement <8 x i16> %c, i16 %x2, i64 7
  %d2 = insertelement <8 x i16> %d, i16 %x3, i64 7
  %t0 = mul <8 x i16> %a2, <i16 3, i16 3, i16 3, i16 3, i16 3, i16 3, i16 3, i16 3>
  %t1 = add <8 x i16> %t0, %b2
  %t2 = mul <8 x i16> %t1, <i16 5, i16 5, i16 5, i16 5, i16 5, i16 5, i16 5, i16 5>
  %t3 = add <8 x i16> %t2, %c2
  %t4 = mul <8 x i16> %t3, <i16 7, i16 7, i16 7, i16 7, i16 7, i16 7, i16 7, i16 7>
  %r = add <8 x i16> %t4, %d2
  ret <8 x i16> %r
}
