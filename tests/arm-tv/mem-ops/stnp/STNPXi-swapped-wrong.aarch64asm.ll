; ERROR: Value mismatch
; the first register goes to the lower address, so the asm returns 2
define i64 @f() {
  ret i64 1
}
