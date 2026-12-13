; CHECK: 1 correct transformations
;
; Code after ebreak is unreachable; the trap path matches the source's.
define i64 @f(i64 %a) {
  %c = icmp eq i64 %a, 0
  br i1 %c, label %t, label %r
t:
  call void @llvm.trap()
  unreachable
r:
  ret i64 %a
}
