; fmv.w.x NaN-boxes only to 32 bits, so the f16 scalar of vfadd.vf reads as
; the canonical NaN, and so does every sum
define i64 @f() "target-features"="+zvfh" {
  ret i64 9079395389357981184
}
