; CHECK: 1 incorrect transformations

; A caller stores only the byte of a zeroext i8 stack argument, so the callee
; can't rely on the rest of the word.
define i64 @test(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h, i8 zeroext %x) {
  %result = zext i8 %x to i64
  ret i64 %result
}
