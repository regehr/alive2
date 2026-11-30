; TEST-ARGS: --single-vscale=8
; llvm.vector.deinterleave2 returns a struct of scalable vectors; RVV
; lowers it to a pair of narrowing shifts
define <vscale x 4 x i32> @test(<vscale x 8 x i32> %v) {
  %d = call {<vscale x 4 x i32>, <vscale x 4 x i32>} @llvm.vector.deinterleave2.nxv8i32(<vscale x 8 x i32> %v)
  %a = extractvalue {<vscale x 4 x i32>, <vscale x 4 x i32>} %d, 0
  %b = extractvalue {<vscale x 4 x i32>, <vscale x 4 x i32>} %d, 1
  %r = sub <vscale x 4 x i32> %a, %b
  ret <vscale x 4 x i32> %r
}
