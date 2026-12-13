define <4 x i16> @f(<4 x i32> %a, <4 x i32> %b) {
  %s = add <4 x i32> %a, %b
  %r = add <4 x i32> %s, splat (i32 32768)
  %h = lshr <4 x i32> %r, splat (i32 16)
  %t = trunc <4 x i32> %h to <4 x i16>
  ret <4 x i16> %t
}
