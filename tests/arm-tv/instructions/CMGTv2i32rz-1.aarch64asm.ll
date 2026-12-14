; a comparison against zero
define <2 x i32> @f(<2 x i32> %a) {
  %c = icmp sgt <2 x i32> %a, zeroinitializer
  %r = sext <2 x i1> %c to <2 x i32>
  ret <2 x i32> %r
}
