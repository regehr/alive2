; CHECK: ERROR: store to a GOT entry
;
; This overwrites g's GOT entry rather than g.
@g = external global i64
define void @test(i64 %x) {
  store i64 %x, ptr @g
  ret void
}
