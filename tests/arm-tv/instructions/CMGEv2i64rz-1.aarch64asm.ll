; a comparison against zero
define <2 x i64> @f(<2 x i64> %a) {
  %c = icmp sge <2 x i64> %a, zeroinitializer
  %r = sext <2 x i1> %c to <2 x i64>
  ret <2 x i64> %r
}
