; ERROR: indirect call through JALR with a nonzero offset is not supported
; an indirect call to an offset from the register
define void @test(ptr %p) {
  call void %p()
  ret void
}
