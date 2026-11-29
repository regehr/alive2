; LMUL = 2 operands take aligned pairs of registers
define <vscale x 4 x i32> @f(<vscale x 4 x i32> %a, <vscale x 4 x i32> %b) {
  %r = call <vscale x 4 x i32> asm "vsetvli t0, zero, e32, m2, ta, ma\0Avsub.vv $0, $1, $2", "=^vr,^vr,^vr,~{x5},~{vl},~{vtype}"(<vscale x 4 x i32> %a, <vscale x 4 x i32> %b)
  ret <vscale x 4 x i32> %r
}
