; CHECK: 1 incorrect transformations
;
; with VLMAX = 8, the implementation chooses vl separately for AVL = 9 and
; AVL = 10, so they need not agree
define i64 @f() {
  ret i64 0
}
