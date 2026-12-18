; ERROR: pointer authentication is not supported
; paciasp and autiasp, spelled hint #25 and hint #29 below Armv8.3
define i32 @f(i32 %0) "sign-return-address"="all" "sign-return-address-key"="a_key" {
  ret i32 %0
}
