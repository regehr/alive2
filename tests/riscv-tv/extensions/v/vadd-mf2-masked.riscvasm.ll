; a masked operation on a fractional group, whose result is widened to a
; whole register
define <8 x i8> @test(<8 x i1> %m, <8 x i8> %a, <8 x i8> %b) {
  %s = add <8 x i8> %a, %b
  %r = select <8 x i1> %m, <8 x i8> %s, <8 x i8> %a
  ret <8 x i8> %r
}
