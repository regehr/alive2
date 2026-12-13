; CHECK: 1 incorrect transformations
;
; Running off the end of the function is not a trap: when a == 0 the
; source traps but the machine runs into whatever code follows.
define i64 @f(i64 %a) {
  %c = icmp eq i64 %a, 0
  br i1 %c, label %u, label %r
u:
  call void @llvm.trap()
  unreachable
r:
  ret i64 %a
}
