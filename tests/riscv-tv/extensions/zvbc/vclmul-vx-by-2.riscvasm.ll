; vclmul.vx by 2 (a constant, so the solver finishes): the
; low half of the carry-less product is x << 1
define void @test(ptr %d, ptr %a) {
  %x = load <2 x i64>, ptr %a
  %r = shl <2 x i64> %x, splat (i64 1)
  store <2 x i64> %r, ptr %d
  ret void
}
