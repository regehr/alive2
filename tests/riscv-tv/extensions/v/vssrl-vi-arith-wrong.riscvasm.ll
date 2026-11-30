; CHECK: 1 incorrect transformations
; a logical scaling shift implemented with the arithmetic vssra
define <vscale x 2 x i32> @test(<vscale x 2 x i32> %x) {
  %q = lshr <vscale x 2 x i32> %x, splat (i32 3)
  %rem = and <vscale x 2 x i32> %x, splat (i32 7)
  %gt = icmp ugt <vscale x 2 x i32> %rem, splat (i32 4)
  %eq = icmp eq <vscale x 2 x i32> %rem, splat (i32 4)
  %odd = trunc <vscale x 2 x i32> %q to <vscale x 2 x i1>
  %tie = and <vscale x 2 x i1> %eq, %odd
  %up = or <vscale x 2 x i1> %gt, %tie
  %inc = zext <vscale x 2 x i1> %up to <vscale x 2 x i32>
  %r = add <vscale x 2 x i32> %q, %inc
  ret <vscale x 2 x i32> %r
}
