; CHECK: ERROR: only float and double supported

; half isn't supported on AArch64, whether or not an instruction uses it

define i32 @f(i32 %a, half %x) {
  ret i32 %a
}
