; ERROR: Only the C and riscv_vector_cc calling conventions are supported
define fastcc i64 @test(i64 %x) {
  ret i64 %x
}
