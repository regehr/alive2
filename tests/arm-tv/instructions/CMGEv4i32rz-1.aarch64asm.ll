; a comparison against zero
define <4 x i32> @f(<4 x i32> %a) {
  %c = icmp sge <4 x i32> %a, zeroinitializer
  %r = sext <4 x i1> %c to <4 x i32>
  ret <4 x i32> %r
}
