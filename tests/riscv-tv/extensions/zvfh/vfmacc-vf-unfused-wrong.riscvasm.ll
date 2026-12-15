; CHECK: 1 incorrect transformations
; claims the product is rounded first
define i64 @f() "target-features"="+zvfh" {
  ret i64 0
}
