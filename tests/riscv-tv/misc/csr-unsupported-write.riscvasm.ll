; CHECK: ERROR: Unsupported instruction: CSRRWI
; only the vector and fixed-point CSRs are modeled
define void @test() {
  ret void
}
