; CHECK-NOT: Transformation seems to be correct!
;
; The .set makes the tail call go to h: the assembler emits a relocation
; against h, not g
declare void @g()
declare void @h()
define void @test() {
  call void @g()
  ret void
}
