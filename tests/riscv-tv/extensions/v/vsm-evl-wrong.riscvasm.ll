; CHECK: 1 incorrect transformations
; the mask has 4 elements at VLEN = 128, so it is one byte, but with
; e8, m1 vl is 16 and vsm.v stores ceil(16 / 8) = 2 bytes, writing past
; the end of the store
define void @test(ptr %p, ptr %q) {
  %m = load <vscale x 2 x i1>, ptr %p
  store <vscale x 2 x i1> %m, ptr %q
  ret void
}
