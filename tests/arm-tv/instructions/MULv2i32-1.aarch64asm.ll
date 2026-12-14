; the low half of each product
define <2 x i32> @f(<2 x i32> %a, <2 x i32> %b) {
  %r = mul <2 x i32> %a, %b
  ret <2 x i32> %r
}
