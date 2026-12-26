; ERROR: Value mismatch
; 1.0 - 3.0 is -2.0, but FABD gives 2.0
define i32 @f() {
  ret i32 u0xC0000000
}
