; CHECK: 1 incorrect transformations
; claims op1's NaN (0x7e03) comes through
define i16 @f() "target-features"="+fullfp16" {
  ret i16 32259
}
