; copying a mask goes through vlm.v and vsm.v
define void @test(ptr %p, ptr %q) {
  %x = load <vscale x 2 x i1>, ptr %p
  store <vscale x 2 x i1> %x, ptr %q
  ret void
}
