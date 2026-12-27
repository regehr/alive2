; CHECK: 1 incorrect transformations
;
; the tail is undisturbed on one path, but agnostic on the other
define i64 @f(i64 %d, i64 %c) {
  %z = icmp eq i64 %c, 0
  %r = select i1 %z, i64 0, i64 0
  ret i64 %r
}
