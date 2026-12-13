; ERROR: Only short vectors 8 and 16 bytes long are supported
define <8 x i32> @f(<8 x i32> %a) {
  ret <8 x i32> %a
}
