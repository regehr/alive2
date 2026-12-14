; sshr by the element width fills each element with its sign bit
define <16 x i8> @f(<16 x i8> %a) {
  %r = ashr <16 x i8> %a, splat (i8 7)
  ret <16 x i8> %r
}
