; vfwmaccbf16.vf vd, rs1, vs2: vd[i] = f[rs1] * vs2[i] + vd[i], with bf16
; multiplicands and f32 vd: 2.0 * 3.0 + 1.0 = 7.0 (0x40e00000)
define i64 @f() "target-features"="+zvfbfwma" {
  ret i64 4674736414298996736
}
