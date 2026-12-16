; CHECK: 1 incorrect transformations
; ld2 puts the second element in v1, but the source expects it in v0's
; lane and the first element in v1's
define <4 x i32> @f(<4 x i32> %a, <4 x i32> %b, ptr %p) {
  %x = load i32, ptr %p
  %q = getelementptr i8, ptr %p, i64 4
  %y = load i32, ptr %q
  %a2 = insertelement <4 x i32> %a, i32 %y, i64 1
  %b2 = insertelement <4 x i32> %b, i32 %x, i64 1
  %r = sub <4 x i32> %a2, %b2
  ret <4 x i32> %r
}
