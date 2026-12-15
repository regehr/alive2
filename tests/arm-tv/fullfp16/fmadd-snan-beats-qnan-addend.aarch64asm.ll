; FPProcessNaNs3(addend, op1, op2): an sNaN in op1 (0x7c01) wins over a
; qNaN addend (0x7e05), and is quieted (0x7e01)
define i16 @f() "target-features"="+fullfp16" {
  ret i16 32257
}
