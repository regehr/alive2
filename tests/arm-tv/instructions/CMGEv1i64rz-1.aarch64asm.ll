define <1 x i64> @f(<1 x i64> %a) {
  %c = icmp sge <1 x i64> %a, zeroinitializer
  %r = sext <1 x i1> %c to <1 x i64>
  ret <1 x i64> %r
}
