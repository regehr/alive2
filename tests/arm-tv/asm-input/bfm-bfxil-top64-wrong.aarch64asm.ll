; CHECK: 1 incorrect
; like bfm-bfxil-top64, but the source shifts by 7 instead of 8

define i64 @f(i64 %a, i64 %b) {
  %hi = and i64 %a, -72057594037927936 ; 0xff00000000000000
  %b7 = lshr i64 %b, 7
  %lo = and i64 %b7, 72057594037927935 ; 0x00ffffffffffffff
  %r = or i64 %hi, %lo
  ret i64 %r
}
