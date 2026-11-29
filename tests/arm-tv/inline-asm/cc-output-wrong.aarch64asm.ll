; CHECK: 1 incorrect transformations
;
; The asm's flags say whether a < b, signed, but the target reads them as
; unsigned.
define i32 @f(i64 %a, i64 %b) {
  %r = call i32 asm "cmp $1, $2", "={@cclt},r,r"(i64 %a, i64 %b)
  ret i32 %r
}
