; CHECK: 1 incorrect transformations
;
; The shift amount in the asm is 3, not 2.
define i64 @f(i64 %a, i64 %b) {
  %s = shl i64 %b, 2
  %r = add i64 %a, %s
  ret i64 %r
}
