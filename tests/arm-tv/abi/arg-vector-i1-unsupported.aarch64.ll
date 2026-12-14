; ERROR: Only vectors of i8, i16, i32, i64, half, bfloat, float, and double are supported
define <2 x i1> @f(<2 x i1> %a) {
  ret <2 x i1> %a
}
