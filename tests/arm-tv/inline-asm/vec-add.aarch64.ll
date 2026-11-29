; a vector operand prints as a V register, so the asm adds the arrangement
define <4 x i32> @f(<4 x i32> %a, <4 x i32> %b) {
  %r = call <4 x i32> asm "add $0.4s, $1.4s, $2.4s", "=w,w,w"(<4 x i32> %a, <4 x i32> %b)
  ret <4 x i32> %r
}
