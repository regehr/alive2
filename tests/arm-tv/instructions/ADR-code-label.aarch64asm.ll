; CHECK: 1 correct transformations
; ADR of a code label is lifted as codeBase plus the label's offset, so
; the difference of two such addresses is a constant

define i64 @f() {
  ret i64 4
}
