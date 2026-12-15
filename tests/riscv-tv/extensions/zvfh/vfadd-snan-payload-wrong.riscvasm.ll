; CHECK: 1 incorrect transformations
; claims the sNaN is quieted with its payload kept
define i64 @f() "target-features"="+zvfh" {
  ret i64 9080802785716698629
}
