; ld2 to one lane: element 0 goes to the lane of v0, element 1 to the
; same lane of v1, and the other lanes are kept
define <4 x i32> @f(<4 x i32> %a, <4 x i32> %b, ptr %p) {
  %x = load i32, ptr %p
  %q = getelementptr i8, ptr %p, i64 4
  %y = load i32, ptr %q
  %a2 = insertelement <4 x i32> %a, i32 %x, i64 1
  %b2 = insertelement <4 x i32> %b, i32 %y, i64 1
  %r = add <4 x i32> %a2, %b2
  ret <4 x i32> %r
}
