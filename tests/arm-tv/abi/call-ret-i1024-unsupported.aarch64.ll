; ERROR: Unsupported Function Return: a 1024-bit value would be returned at INDIRECT X8 by a callee
declare i1024 @g()
define i64 @f() {
  %r = call i1024 @g()
  %t = trunc i1024 %r to i64
  ret i64 %t
}
