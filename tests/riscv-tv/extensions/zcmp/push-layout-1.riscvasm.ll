; CHECK: 1 correct transformations
;
; the slots cm.push uses: s1 at sp+stack_adj-8, s0 below it, ra lowest.
; the function reads them back with ordinary loads after the push
define i64 @f(i64 %a) {
  ret i64 %a
}
