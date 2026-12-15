; CHECK: 1 incorrect transformations
; claims the addend comes through
define i64 @f() "target-features"="+fullfp16" {
  ret i64 9080802785716698629
}
