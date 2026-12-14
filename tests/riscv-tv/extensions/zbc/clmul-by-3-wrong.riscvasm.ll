; CHECK: 1 incorrect transformations
;
; a carry-less multiply by 3 is not a * 3
define i64 @f(i64 %a) {
  %r = mul i64 %a, 3
  ret i64 %r
}
