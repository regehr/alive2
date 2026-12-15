; a NaN result is the canonical f16 NaN, 0x7e00, whatever the inputs'
; payloads
define i64 @f() "target-features"="+zvfh" {
  ret i64 9079395389357981184
}
