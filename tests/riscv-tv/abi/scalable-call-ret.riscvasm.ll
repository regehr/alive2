; CHECK: 1 correct transformations
; @produce leaves its result in v8, which is where @test returns it
declare <vscale x 2 x i32> @produce()
define <vscale x 2 x i32> @test() {
  %r = call <vscale x 2 x i32> @produce()
  ret <vscale x 2 x i32> %r
}
