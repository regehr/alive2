; CHECK: 1 incorrect transformations
;
; The asm writes v8, which it declares clobbered, but the sum is kept in v8
; across the asm.
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %s = add <vscale x 2 x i32> %a, %b
  call void asm sideeffect "vsetvli t0, zero, e32, m1, ta, ma\0Avmv.v.i v8, 0", "~{v8},~{x5},~{vl},~{vtype}"()
  ret <vscale x 2 x i32> %s
}
