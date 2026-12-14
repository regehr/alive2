; ERROR: JALR with an unsupported link register is not supported
define void @test(ptr %p) {
  call void %p()
  ret void
}
