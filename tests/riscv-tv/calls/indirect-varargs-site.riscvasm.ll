; ERROR: varargs not supported
; the call site is variadic but the function it calls is not, and the
; assembly calls it through a register
declare void @g(i64)
define void @test() {
  call void (i64, ...) @g(i64 1)
  ret void
}
