; the call site, rather than the declaration, says noreturn
declare void @g()
define void @test() {
  call void @g() noreturn
  unreachable
}
