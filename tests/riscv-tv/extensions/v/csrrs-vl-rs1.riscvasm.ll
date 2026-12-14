; ERROR: Unsupported instruction: CSRRS
; csrrs with a source register other than zero writes the CSR
define void @test(ptr %p, i64 %n) {
  ret void
}
