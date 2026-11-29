; a fractional-LMUL type sits in the low half of one register
define <vscale x 1 x i32> @f(<vscale x 1 x i32> %a, <vscale x 1 x i32> %b) {
  %r = call <vscale x 1 x i32> asm "vsetvli t0, zero, e32, mf2, ta, ma\0Avand.vv $0, $1, $2", "=^vr,^vr,^vr,~{x5},~{vl},~{vtype}"(<vscale x 1 x i32> %a, <vscale x 1 x i32> %b)
  ret <vscale x 1 x i32> %r
}
