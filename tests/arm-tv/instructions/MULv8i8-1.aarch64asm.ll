; the low half of each product
define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %r = mul <8 x i8> %a, %b
  ret <8 x i8> %r
}
