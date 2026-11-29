; x: a 128-bit value in one of v0-v15
define <16 x i8> @f(<16 x i8> %a, <16 x i8> %b) {
  %r = call <16 x i8> asm "eor $0.16b, $1.16b, $2.16b", "=w,w,x"(<16 x i8> %a, <16 x i8> %b)
  ret <16 x i8> %r
}
