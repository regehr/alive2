; ERROR: vfwmaccbf16 is reserved unless SEW = 16
define i64 @f() "target-features"="+zvfbfwma" {
  ret i64 0
}
