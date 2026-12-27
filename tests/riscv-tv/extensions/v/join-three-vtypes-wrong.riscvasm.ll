; CHECK: 1 incorrect transformations
;
; three different vtypes reach the vmv.v.i, and the source has the wrong
; result for one of them
define i64 @f(i64 %d, i64 %c) {
  %a = icmp eq i64 %c, 0
  %b = icmp eq i64 %c, 1
  %t = select i1 %b, i64 4294967297, i64 4294967297
  %r = select i1 %a, i64 281479271743489, i64 %t
  ret i64 %r
}
