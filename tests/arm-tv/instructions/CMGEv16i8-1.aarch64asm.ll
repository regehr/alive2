; each element is all ones where the comparison holds and zero elsewhere
define <16 x i8> @f(<16 x i8> %a, <16 x i8> %b) {
  %c = icmp sge <16 x i8> %a, %b
  %r = sext <16 x i1> %c to <16 x i8>
  ret <16 x i8> %r
}
