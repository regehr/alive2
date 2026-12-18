; ERROR: pointer authentication is not supported
; pacibsp and autibsp, spelled hint #27 and hint #31 below Armv8.3
define i32 @f(i32 %0) "sign-return-address"="all" "sign-return-address-key"="b_key" {
  ret i32 %0
}
