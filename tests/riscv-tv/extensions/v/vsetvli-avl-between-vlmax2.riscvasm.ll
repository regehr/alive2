; TEST-ARGS: --single-vscale=2
; with VLMAX = 2 and AVL = 3, ceil(AVL / 2) = VLMAX, so there is no choice
define i64 @f() {
  ret i64 2
}
