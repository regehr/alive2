; ERROR: we don't support the byval parameter attribute yet
define i32 @f(ptr byval(i32) %p) {
  %v = load i32, ptr %p
  ret i32 %v
}
