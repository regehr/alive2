; mask operands
define <vscale x 8 x i1> @f(<vscale x 8 x i1> %a, <vscale x 8 x i1> %b) {
  %r = call <vscale x 8 x i1> asm "vsetvli t0, zero, e8, m1, ta, ma\0Avmand.mm $0, $1, $2", "=^vr,^vr,^vr,~{x5},~{vl},~{vtype}"(<vscale x 8 x i1> %a, <vscale x 8 x i1> %b)
  ret <vscale x 8 x i1> %r
}
