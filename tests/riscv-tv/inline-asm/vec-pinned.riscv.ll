; operands pinned to vector registers, as in LLVM's rvv/inline-asm.ll
define <vscale x 16 x i8> @f(<vscale x 16 x i8> %a, <vscale x 16 x i8> %b) {
  %r = call <vscale x 16 x i8> asm "vsetvli t0, zero, e8, m2, ta, ma\0Avadd.vv $0, $1, $2", "={v0},{v2},{v4},~{x5},~{vl},~{vtype}"(<vscale x 16 x i8> %a, <vscale x 16 x i8> %b)
  ret <vscale x 16 x i8> %r
}
