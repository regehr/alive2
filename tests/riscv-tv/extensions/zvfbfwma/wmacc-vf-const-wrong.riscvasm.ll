; CHECK: 1 incorrect transformations
; claims the scalar is read as a half (0x4000 is 2.0 either way, but 0x4040
; is 3.0 only as a bf16; as a half it is 2.125): 2.0 * 2.125 + 1.0 = 5.25
define i64 @f() "target-features"="+zvfbfwma" {
  ret i64 4658973815599529984
}
