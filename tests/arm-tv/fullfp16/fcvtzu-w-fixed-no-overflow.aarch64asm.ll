; fcvtzu w0, h0, #20 on 1.0 is 2^20: the product doesn't fit in half,
; but FPToFixed scales exactly
define i32 @f() "target-features"="+fullfp16" {
  ret i32 1048576
}
