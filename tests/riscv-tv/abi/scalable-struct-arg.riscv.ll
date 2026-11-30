; the calling convention model does not cover struct arguments
; CHECK: ERROR: we don't support structures in arguments yet
define <vscale x 2 x i32> @test({<vscale x 2 x i32>, <vscale x 2 x i32>} %s) {
  %a = extractvalue {<vscale x 2 x i32>, <vscale x 2 x i32>} %s, 1
  ret <vscale x 2 x i32> %a
}
