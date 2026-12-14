; a callee with a noalias return keeps the attribute in the lifted module
declare noalias ptr @g()
define ptr @f() {
  %r = call ptr @g()
  ret ptr %r
}
