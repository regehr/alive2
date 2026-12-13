define <4 x i16> @f(<4 x i16> %a) {
  %c = icmp sge <4 x i16> %a, zeroinitializer
  %r = sext <4 x i1> %c to <4 x i16>
  ret <4 x i16> %r
}
