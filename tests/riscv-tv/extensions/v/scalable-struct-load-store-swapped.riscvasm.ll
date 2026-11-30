; CHECK: 1 incorrect transformations
; the copy stores the struct's two fields in swapped order
define void @test(ptr %p, ptr %q) {
  %x = load {<vscale x 2 x i32>, <vscale x 2 x i32>}, ptr %p
  store {<vscale x 2 x i32>, <vscale x 2 x i32>} %x, ptr %q
  ret void
}
