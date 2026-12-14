; CHECK: 1 incorrect transformations
; bltu is an unsigned comparison
define i64 @test(i64 %a, i64 %b) {
  %c = icmp slt i64 %a, %b
  %r = select i1 %c, i64 1, i64 2
  ret i64 %r
}
