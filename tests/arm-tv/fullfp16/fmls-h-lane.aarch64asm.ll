; fmls h0, h1, v2.h[3]: 1.0 - 3.0 * 0.5 = -0.5 (0xb800)
define i16 @f() "target-features"="+fullfp16" {
  ret i16 47104
}
