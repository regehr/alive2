; FABD is FPAbs(FPSub(a, b)): a negative qNaN (0xfe05) comes out positive
define i64 @f() "target-features"="+fullfp16" {
  ret i64 9080802785716698629
}
