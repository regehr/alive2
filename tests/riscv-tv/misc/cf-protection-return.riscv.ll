; ERROR: cf-protection-return not supported
define void @test() {
  ret void
}
!llvm.module.flags = !{!0}
!0 = !{i32 8, !"cf-protection-return", i32 1}
