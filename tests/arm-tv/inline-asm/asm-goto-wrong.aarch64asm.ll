; CHECK: 1 incorrect transformations
;
; The target swaps asm goto's destinations: the asm's branch to its label
; reaches the fallthrough code.
define i32 @f(i64 %a) {
  callbr void asm "cbz $0, ${1:l}", "r,!i"(i64 %a) to label %fall [label %taken]
fall:
  ret i32 0
taken:
  ret i32 1
}
