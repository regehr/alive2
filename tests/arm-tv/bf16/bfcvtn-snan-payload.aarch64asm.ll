; FPConvertBF in every lane of BFCVTN: 0x7f812345 -> 0x7fc1
define i64 @f() "target-features"="+bf16" {
  ret i64 9205779582370807745
}
