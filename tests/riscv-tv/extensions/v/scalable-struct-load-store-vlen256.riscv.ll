; TEST-ARGS: --single-vscale=4
; a homogeneous struct of scalable vectors is sized, so it can be loaded
; and stored whole; its second field is at offset vlenb
define void @test(ptr %p, ptr %q) {
  %x = load {<vscale x 2 x i32>, <vscale x 2 x i32>}, ptr %p
  store {<vscale x 2 x i32>, <vscale x 2 x i32>} %x, ptr %q
  ret void
}
