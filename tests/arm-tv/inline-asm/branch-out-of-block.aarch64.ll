; ERROR: inline asm: a branch to a label outside the asm block is not supported
define void @f() {
  call void asm sideeffect "b somewhere", ""()
  ret void
}
