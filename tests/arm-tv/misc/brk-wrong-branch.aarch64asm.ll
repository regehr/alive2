; CHECK: 1 incorrect transformations
;
; The branch is inverted, so the target traps when a != 0.
define i64 @f(i64 %a) {
  %c = icmp eq i64 %a, 0
  br i1 %c, label %t, label %r
t:
  call void @llvm.trap()
  unreachable
r:
  ret i64 %a
}
