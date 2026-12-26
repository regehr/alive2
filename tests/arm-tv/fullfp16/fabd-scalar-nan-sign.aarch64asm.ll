; FABD is FPAbs(FPSub(a, b)): a negative qNaN comes out positive. the rest
; of the register is zeroed
define i64 @f() "target-features"="+fullfp16" {
  ret i64 32261
}
