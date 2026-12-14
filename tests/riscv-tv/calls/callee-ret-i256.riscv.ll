; ERROR: Unsupported Function Return: a 256-bit value would be returned at INDIRECT r0 by a callee
declare i256 @g()
define i64 @test() {
  %v = call i256 @g()
  %r = trunc i256 %v to i64
  ret i64 %r
}
