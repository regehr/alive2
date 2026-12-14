; a noreturn callee stays noreturn in the lifted module
declare void @g() noreturn
define void @f() {
  call void @g()
  unreachable
}
