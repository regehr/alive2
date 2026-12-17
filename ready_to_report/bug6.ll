declare ptr @valloc(i64)
define ptr @src() {
  %p = call ptr @valloc(i64 8)
  ret ptr %p
}
define ptr @tgt() {
  unreachable
}
