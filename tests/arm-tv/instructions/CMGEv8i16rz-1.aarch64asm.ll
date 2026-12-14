; a comparison against zero
define <8 x i16> @f(<8 x i16> %a) {
  %c = icmp sge <8 x i16> %a, zeroinitializer
  %r = sext <8 x i1> %c to <8 x i16>
  ret <8 x i16> %r
}
