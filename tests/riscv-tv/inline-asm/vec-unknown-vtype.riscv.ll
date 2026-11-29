; without its own vsetvli, the asm depends on the vtype it happens to run
; under, which isn't known
; ERROR: inline asm: the vtype for this vector instruction is not statically known
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call <vscale x 2 x i32> asm "vadd.vv $0, $1, $2", "=^vr,^vr,^vr"(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b)
  ret <vscale x 2 x i32> %r
}
