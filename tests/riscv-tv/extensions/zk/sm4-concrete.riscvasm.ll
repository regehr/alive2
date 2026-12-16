; CHECK: 1 correct transformations
;
; XOR of SM4 and SM3 instruction results on 4 inputs each; the expected
; value comes from running the same code under qemu-riscv64 -cpu max
define i64 @f() {
  ret i64 -2031733829
}
