; ERROR: we don't support the byval parameter attribute yet

; The call has byval, but the callee's declaration doesn't

declare void @g(ptr)
define void @f(ptr %p) {
  call void @g(ptr byval(i64) %p)
  ret void
}
