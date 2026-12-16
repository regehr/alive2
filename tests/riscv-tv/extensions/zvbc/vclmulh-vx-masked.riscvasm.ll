; masked vclmulh.vx by 2 with the mask-undisturbed policy: lane 0 is
; active (v0 = 1) and gets x >> 63; lane 1 keeps vd's old value
define void @test(ptr %d, ptr %a, ptr %b) {
  %x = load <2 x i64>, ptr %a
  %y = load <2 x i64>, ptr %b
  %x0 = extractelement <2 x i64> %x, i64 0
  %h = lshr i64 %x0, 63
  %r = insertelement <2 x i64> %y, i64 %h, i64 0
  store <2 x i64> %r, ptr %d
  ret void
}
