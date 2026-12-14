; jr through a register other than ra is an indirect tail call
define i64 @test(ptr %p, i64 %a) {
  %r = tail call i64 %p(i64 %a)
  ret i64 %r
}
