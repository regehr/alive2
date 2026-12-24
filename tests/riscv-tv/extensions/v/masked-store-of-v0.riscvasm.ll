; CHECK: error: a source vector register group cannot overlap the mask register
; v0 would be read both as data and as the mask, with different EEWs,
; which is reserved. the assembler rejects this before the lifter sees it
define void @test(ptr %dst) {
  ret void
}
