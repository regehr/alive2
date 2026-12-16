; vclmulh.vx by 5: the high half of x ^ (x << 2), taken over 128 bits,
; is x >> 62
define void @test(ptr %d, ptr %a) {
  %x = load <2 x i64>, ptr %a
  %r = lshr <2 x i64> %x, splat (i64 62)
  store <2 x i64> %r, ptr %d
  ret void
}
