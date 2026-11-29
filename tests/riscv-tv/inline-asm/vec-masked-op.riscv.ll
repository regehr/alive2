; a masked operation, with the mask in v0 (vm) and the passthru tied
define <vscale x 2 x i64> @f(<vscale x 2 x i64> %pt, <vscale x 2 x i64> %a, <vscale x 2 x i64> %b, <vscale x 2 x i1> %m) {
  %r = call <vscale x 2 x i64> asm "vsetvli t0, zero, e64, m2, tu, mu\0Avadd.vv $0, $2, $3, $4.t", "=^vr,0,^vr,^vr,^vm,~{x5},~{vl},~{vtype}"(<vscale x 2 x i64> %pt, <vscale x 2 x i64> %a, <vscale x 2 x i64> %b, <vscale x 2 x i1> %m)
  ret <vscale x 2 x i64> %r
}
