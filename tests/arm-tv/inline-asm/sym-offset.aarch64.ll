; ERROR: inline asm: symbol operand 0 has an offset, which is not supported
@var = global [2 x i64] zeroinitializer

define void @f() {
  call void asm sideeffect "adrp x0, $0", "S,~{x0}"(ptr getelementptr (i8, ptr @var, i64 8))
  ret void
}
