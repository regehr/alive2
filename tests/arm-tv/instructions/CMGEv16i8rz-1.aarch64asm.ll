; a comparison against zero
define <16 x i8> @f(<16 x i8> %a) {
  %c = icmp sge <16 x i8> %a, zeroinitializer
  %r = sext <16 x i1> %c to <16 x i8>
  ret <16 x i8> %r
}
