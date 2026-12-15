; CHECK: 1 incorrect transformations
; claims round to nearest (1.0, 0x3f800000)
define i64 @f() {
  ret i64 4575657222473777152
}
