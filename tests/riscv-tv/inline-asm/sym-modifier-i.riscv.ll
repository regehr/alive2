; i prints i for a symbol
@g = global i32 7
define void @f() {
  call void asm sideeffect "// ${0:i}", "S"(ptr @g)
  ret void
}
