; ERROR: we don't support the byval parameter attribute yet
declare void @g(ptr byval(i32))
define void @f(ptr %p) {
  call void @g(ptr byval(i32) %p)
  ret void
}
