declare i64 @g(i64)
define i64 @test(i64 %a) {
  %r = tail call i64 @g(i64 %a)
  ret i64 %r
}
