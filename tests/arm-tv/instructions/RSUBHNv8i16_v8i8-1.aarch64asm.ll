; rsubhn computes the high half of the rounded difference
define <8 x i8> @f(<8 x i16> %a, <8 x i16> %b) {
  %s = sub <8 x i16> %a, %b
  %t = add <8 x i16> %s, splat (i16 128)
  %h = lshr <8 x i16> %t, splat (i16 8)
  %n = trunc <8 x i16> %h to <8 x i8>
  %r = add <8 x i8> %n, zeroinitializer
  ret <8 x i8> %r
}
