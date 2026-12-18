; ERROR: pointer authentication is not supported
; TEST-ARGS: -mattr=+pauth
; paciasp, from Armv8.3
define i32 @f(i32 %0) "sign-return-address"="all" "sign-return-address-key"="a_key" {
  ret i32 %0
}
