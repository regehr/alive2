; a 64-bit vector sits in the low half of its V register
define <2 x i32> @f(<2 x i32> %a, <2 x i32> %b) {
  %r = call <2 x i32> asm "sub $0.2s, $1.2s, $2.2s", "=w,w,w"(<2 x i32> %a, <2 x i32> %b)
  ret <2 x i32> %r
}
