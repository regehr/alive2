; the same, from 64 to 32 bits
define <vscale x 2 x i32> @test(<vscale x 2 x i64> %x) {
  %m = call <vscale x 2 x i64> @llvm.umin.nxv2i64(<vscale x 2 x i64> %x, <vscale x 2 x i64> splat (i64 4294967295))
  %r = trunc <vscale x 2 x i64> %m to <vscale x 2 x i32>
  ret <vscale x 2 x i32> %r
}
