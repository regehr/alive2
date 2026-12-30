; ERROR: we don't support the byval parameter attribute yet

; An indirect call has no declaration to check

define void @f(ptr %fp, ptr %p) {
  call void %fp(ptr byval(i64) %p)
  ret void
}
