; llc narrows f64 to f16 in two steps, vfncvt.rod.f.f.w then vfncvt.f.f.w.
; 1 + 2^-11 + 2^-40 is just above the midpoint between two f16 values, so
; it rounds up to 1 + 2^-10 (0x3c01); rounding to nearest in both steps
; would hit the midpoint exactly and round to 1.0 instead
define i64 @f() "target-features"="+zvfh" {
  ret i64 4323803093251734529
}
