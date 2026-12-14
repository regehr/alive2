; ld1 to one lane of v31
define <4 x i32> @f(<4 x i32> %v, ptr %p) {
  %x = load i32, ptr %p
  %r = insertelement <4 x i32> %v, i32 %x, i64 2
  ret <4 x i32> %r
}
