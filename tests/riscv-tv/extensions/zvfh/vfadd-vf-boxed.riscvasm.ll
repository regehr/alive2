; fmv.h.x NaN-boxes to 64 bits: 1.0 + 1.0 = 2.0 (0x4000)
define i64 @f() "target-features"="+zvfh" {
  ret i64 4611756388245323776
}
