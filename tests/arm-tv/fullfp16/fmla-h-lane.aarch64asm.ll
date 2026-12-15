; fmla h0, h1, v2.h[3]: 1.0 + 3.0 * 0.5 = 2.5 (0x4100); the other lanes of
; v2 hold 3.0
define i16 @f() "target-features"="+fullfp16" {
  ret i16 16640
}
