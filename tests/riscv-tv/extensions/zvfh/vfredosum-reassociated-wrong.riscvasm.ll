; CHECK: 1 incorrect transformations
; claims the 1s are added together first: 2050 (0x6801)
define i16 @f() "target-features"="+zvfh" {
  ret i16 26625
}
