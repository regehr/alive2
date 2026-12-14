; orr with a shifted 8-bit immediate
define <2 x i32> @f(<2 x i32> %a) {
  %r = or <2 x i32> %a, splat (i32 4608)
  ret <2 x i32> %r
}
