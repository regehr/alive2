; TEST-ARGS: -tgt-unroll=4
; CHECK: 1 incorrect transformations
;
; the loop is entered with e32, but its back edge has e16
define i64 @f(i64 %d, i64 %c) {
  %z = icmp eq i64 %c, 0
  %r = select i1 %z, i64 8589934594, i64 8589934594
  ret i64 %r
}
