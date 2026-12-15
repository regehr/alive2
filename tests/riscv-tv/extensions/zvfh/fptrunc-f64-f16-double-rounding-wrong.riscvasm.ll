; CHECK: 1 incorrect transformations
; claims the double-rounded result
define i64 @f() "target-features"="+zvfh" {
  ret i64 4323521613979991040
}
