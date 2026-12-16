; CHECK: 1 correct transformations
;
; XOR of the AES instructions' results on 4 inputs each; the expected
; value comes from running the same code under qemu-riscv64 -cpu max
define i64 @f() {
  ret i64 6324508774788676824
}
