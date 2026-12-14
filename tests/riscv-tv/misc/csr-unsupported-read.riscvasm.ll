; CHECK: ERROR: Unsupported instruction: CSRRS
; only the vector and fixed-point CSRs are modeled
define i64 @test() {
  ret i64 0
}
