; a vector asm that sets its own vtype, LMUL = 1
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call <vscale x 2 x i32> asm "vsetvli t0, zero, e32, m1, ta, ma\0Avadd.vv $0, $1, $2", "=^vr,^vr,^vr,~{x5},~{vl},~{vtype}"(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b)
  ret <vscale x 2 x i32> %r
}
