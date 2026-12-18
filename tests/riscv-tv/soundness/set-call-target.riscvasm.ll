; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; The .set makes the tail call go to h: the assembler emits a relocation
; against h, not g. The lifter ignores symbol assignments.
declare void @g()
declare void @h()
define void @test() {
  call void @g()
  ret void
}
