; ERROR: inline asm: the asm must end in its code section
define void @f() {
  call void asm sideeffect "nop\0A.data\0A.word 0", ""()
  ret void
}
