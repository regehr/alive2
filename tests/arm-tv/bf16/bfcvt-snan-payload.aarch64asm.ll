; FPConvertBF: a NaN goes through FPConvertNaN, which keeps the sign, sets
; the quiet bit and keeps the top of the payload: 0xff812345 -> 0xffc1
define i16 @f() "target-features"="+bf16" {
  ret i16 -63
}
