; the calling convention model does not cover struct return values
; CHECK: ERROR: we don't support structures in return values yet
define {<vscale x 2 x i32>, <vscale x 2 x i32>} @test(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %s = insertvalue {<vscale x 2 x i32>, <vscale x 2 x i32>} poison, <vscale x 2 x i32> %a, 0
  %t = insertvalue {<vscale x 2 x i32>, <vscale x 2 x i32>} %s, <vscale x 2 x i32> %b, 1
  ret {<vscale x 2 x i32>, <vscale x 2 x i32>} %t
}
