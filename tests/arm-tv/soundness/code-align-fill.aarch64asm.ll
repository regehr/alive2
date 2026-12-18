; CHECK-NOT: Transformation seems to be correct!
;
; An explicit fill value makes the assembler pad with 0xff bytes rather than
; nops, and execution runs into them
define i64 @test(i64 %x) {
  ret i64 %x
}
