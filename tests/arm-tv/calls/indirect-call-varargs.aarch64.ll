; CHECK: ERROR: varargs not supported
;
; Only the fixed arguments of an indirect variadic call were marshaled,
; so llc's correct code for this used to be reported as incorrect.
define void @f(ptr %p) {
  call void (i32, ...) %p(i32 1, i32 2)
  ret void
}
