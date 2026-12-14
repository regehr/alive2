; ERROR: stack probing not supported
define void @test() {
  ret void
}
!llvm.module.flags = !{!0}
!0 = !{i32 4, !"probe-stack", !"inline-asm"}
