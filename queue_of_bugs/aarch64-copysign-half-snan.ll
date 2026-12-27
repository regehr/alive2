; copysign on half turns an SNaN into a QNaN. LangRef: "if the input is a NaN,
; then the quiet/signaling bit and payload are perfectly preserved."
;
; Without +fullfp16, llc -mtriple=aarch64 converts both operands to float and
; the result back to half, and fcvt quiets SNaNs. riscv64 verifies.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu <this file>
; which reports "Value mismatch" with %a = 0x7c02, source value 0x7c02, target
; value 0x7e02
;
; found in CodeGen/AArch64/fcopysign.ll, copysign_f16, and others

define half @f(half %a, half %b) {
  %r = call half @llvm.copysign.f16(half %a, half %b)
  ret half %r
}
