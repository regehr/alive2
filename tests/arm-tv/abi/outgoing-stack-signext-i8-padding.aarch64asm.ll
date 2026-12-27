; CHECK: 1 correct transformations

; An i8 stack argument is just a byte, even with signext: AAPCS64 leaves the
; rest of the slot unspecified, and the callee extends the byte itself.
declare void @consume(i64, i64, i64, i64, i64, i64, i64, i64, i8 signext)
define void @test(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h) {
  %anchor = add i64 0, 0
  call void @consume(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f, i64 %g, i64 %h, i8 -1)
  ret void
}
