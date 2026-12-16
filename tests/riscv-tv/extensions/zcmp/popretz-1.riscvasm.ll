; CHECK: 1 correct transformations
;
; cm.popretz restores the registers, zeroes a0 and returns
define i64 @f(i64 %a) {
  ret i64 0
}
