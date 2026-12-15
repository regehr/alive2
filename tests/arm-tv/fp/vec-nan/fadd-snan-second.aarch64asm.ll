; FPProcessNaNs in every lane of FADD: an sNaN in the second operand
; (0x7f800002) wins over a qNaN in the first (0x7fc00001), quieted
define i64 @f() {
  ret i64 9205357649078517762
}
