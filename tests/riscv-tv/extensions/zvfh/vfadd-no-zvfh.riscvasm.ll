; ERROR: vector half-precision arithmetic needs Zvfh
; Zvfhmin's conversions don't make f16 arithmetic legal
define <2 x half> @f(<2 x half> %x, <2 x half> %y) "target-features"="+zvfhmin" {
  %r = fadd <2 x half> %x, %y
  ret <2 x half> %r
}
