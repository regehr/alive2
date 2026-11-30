; llc cannot legalize scalable vectors of i128
; CHECK: ERROR: scalable vectors of integers other than i1, i8, i16, i32, and i64 are not supported
define void @test(ptr %p, ptr %q) {
  %x = load <vscale x 2 x i128>, ptr %p
  store <vscale x 2 x i128> %x, ptr %q
  ret void
}
