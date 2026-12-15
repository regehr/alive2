; vfmacc.vf vd, fs1, vs2: vd = fs1 * vs2 + vd with one rounding.
; (1 + 2^-10)^2 - (1 + 2^-9) = 2^-20 (0x0010, a subnormal), which an
; unfused multiply-add would round to 0
define i64 @f() "target-features"="+zvfh" {
  ret i64 4503668347895824
}
