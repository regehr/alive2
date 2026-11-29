; floating-point vector operands
define <vscale x 2 x float> @f(<vscale x 2 x float> %a, <vscale x 2 x float> %b) {
  %r = call <vscale x 2 x float> asm "vsetvli t0, zero, e32, m1, ta, ma\0Avfadd.vv $0, $1, $2", "=^vr,^vr,^vr,~{x5},~{vl},~{vtype}"(<vscale x 2 x float> %a, <vscale x 2 x float> %b)
  ret <vscale x 2 x float> %r
}
