; llc keeps a branch to an empty label at the end of the function for the
; unreachable block. Falling off the end there is fine, since the source
; is UB on that path.
define i64 @f(i64 %a) {
  %c = icmp eq i64 %a, 0
  br i1 %c, label %u, label %r
u:
  unreachable
r:
  ret i64 %a
}
