; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; An explicit fill value makes the assembler pad with 0xff bytes rather than
; nops, and execution runs into them. The lifter treats the padding as nops.
define i64 @test(i64 %x) {
  ret i64 %x
}
