; CHECK: 1 correct
;
; the lifter's own entry block used to be named entry, so a branch to an
; asm label of that name went to the wrong block

define i64 @f(i64 %a) {
  %z = icmp eq i64 %a, 0
  %r = select i1 %z, i64 1, i64 %a
  ret i64 %r
}
