; TEST-ARGS: -tgt-unroll=4
;
; the loop is entered with e32, but its back edge has e16
define i64 @f(i64 %d, i64 %c) {
  %z = icmp eq i64 %c, 0
  %r = select i1 %z, i64 281483566710786, i64 281483566710786
  ret i64 %r
}
