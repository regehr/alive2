; fmv.w.x boxes the scalar only to single precision, so vfwmaccbf16.vf
; reads it as the canonical bf16 NaN, and every lane is the canonical f32
; NaN (0x7fc00000)
define i64 @f() "target-features"="+zvfbfwma" {
  ret i64 9205357640488583168
}
