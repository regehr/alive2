; CHECK: 1 incorrect transformations
; claims the payload is kept, as on AArch64
define i64 @f() "target-features"="+zvfbfmin" {
  ret i64 9205779582370807745
}
