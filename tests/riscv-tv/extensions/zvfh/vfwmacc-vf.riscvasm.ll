; vfwmacc.vf at SEW = 16: f32 vd += f16 fs1 * f16 vs2, the product exact:
; (1 + 2^-10)^2 + 0 = 1 + 2^-9 + 2^-20 (0x3f804008), which an f16 product
; couldn't hold
define i64 @f() "target-features"="+zvfh" {
  ret i64 4575727625577709576
}
