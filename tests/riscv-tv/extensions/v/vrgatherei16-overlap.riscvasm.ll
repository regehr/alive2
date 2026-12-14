; ERROR: destination group overlaps a source group, which is reserved for this instruction
; the index group, with EMUL = 1, is the second register of the destination
; group, with LMUL = 2: an overlap the assembler does not catch
define void @test(ptr %p, i64 %n) {
  ret void
}
