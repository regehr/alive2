; srlw shifts the low 32 bits by the low 5 bits of rs2; sraiw by an
; immediate; both sign-extend the 32-bit result
define i64 @test(i64 %a, i64 %b) {
  %a32 = trunc i64 %a to i32
  %b32 = trunc i64 %b to i32
  %m = and i32 %b32, 31
  %x = lshr i32 %a32, %m
  %y = ashr i32 %a32, 7
  %s = add i32 %x, %y
  %r = sext i32 %s to i64
  ret i64 %r
}
