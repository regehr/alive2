; CHECK: 1 incorrect transformations

; @g follows the vector calling convention variant, but that preserves
; only v1-v7 and v24-v31, not the v10 that %b is kept in here
declare riscv_vector_cc <vscale x 2 x i32> @g(<vscale x 2 x i32>)
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call riscv_vector_cc <vscale x 2 x i32> @g(<vscale x 2 x i32> %a)
  %s = add <vscale x 2 x i32> %r, %b
  ret <vscale x 2 x i32> %s
}
