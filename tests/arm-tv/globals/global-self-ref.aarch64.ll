; A global whose initializer refers to itself must be lifted once, not as a
; second copy that the first one points to

@self = constant ptr @self

define i1 @f() {
  %p = load ptr, ptr @self
  %c = icmp eq ptr %p, @self
  ret i1 %c
}
