define <8 x i8> @f(<8 x i8> %a) {
  %c = icmp sle <8 x i8> %a, zeroinitializer
  %r = sext <8 x i1> %c to <8 x i8>
  ret <8 x i8> %r
}
