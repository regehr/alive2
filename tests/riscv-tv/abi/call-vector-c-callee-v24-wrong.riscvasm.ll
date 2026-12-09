; CHECK: 1 incorrect transformations

; the code llc emits for a riscv_vector_cc @g, which keeps %b in v24
; across the call; but this @g has the C calling convention, which
; preserves no vector registers
declare <vscale x 2 x i32> @g(<vscale x 2 x i32>)
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call <vscale x 2 x i32> @g(<vscale x 2 x i32> %a)
  %s = add <vscale x 2 x i32> %r, %b
  ret <vscale x 2 x i32> %s
}
