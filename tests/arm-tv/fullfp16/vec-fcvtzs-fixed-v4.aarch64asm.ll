; fcvtzs v0.4h, v0.4h, #4 on 1.0, 65504.0, -0.5 and a NaN: 16, saturated
; 32767, -8, and 0
define i64 @f() "target-features"="+fullfp16" {
  ret i64 281442764390416
}
