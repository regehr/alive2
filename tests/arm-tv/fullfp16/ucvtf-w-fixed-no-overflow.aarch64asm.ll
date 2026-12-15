; ucvtf h0, w0, #2 on 65520 is 16380, which rounds to 16384.0 (0x7400);
; converting 65520 to half first would overflow
define i16 @f() "target-features"="+fullfp16" {
  ret i16 29696
}
