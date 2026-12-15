; vfwmaccbf16.vv vd, vs1, vs2: vd[i] = vs1[i] * vs2[i] + vd[i]:
; 2.0 * 3.0 + 1.0 = 7.0 (0x40e00000), with an exact product: a bf16
; product doesn't round in f32
define i64 @f() "target-features"="+zvfbfwma" {
  ret i64 4674736414298996736
}
