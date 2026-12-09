; CHECK: 1 correct transformations

; @g follows the vector calling convention variant, which preserves
; v24-v31, so llc keeps %b in v24 across the call
declare riscv_vector_cc <vscale x 2 x i32> @g(<vscale x 2 x i32>)
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call riscv_vector_cc <vscale x 2 x i32> @g(<vscale x 2 x i32> %a)
  %s = add <vscale x 2 x i32> %r, %b
  ret <vscale x 2 x i32> %s
}
