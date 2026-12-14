; ERROR: inline asm: lifted asm declares 'llvm.assert' with the wrong type
; the source declares the lifter's own llvm.assert, with another type
declare void @llvm.assert(i32)
define void @f(i64 %x) {
  call void asm sideeffect "mov x19, $0", "r"(i64 %x)
  ret void
}
