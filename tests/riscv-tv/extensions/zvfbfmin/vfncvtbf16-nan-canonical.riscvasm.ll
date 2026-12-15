; a NaN result is the canonical NaN (0x7fc0), not the converted payload
; that AArch64's BFCVTN would give (0x7fc1)
define i64 @f() "target-features"="+zvfbfmin" {
  ret i64 9205498103099064256
}
