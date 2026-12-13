; ERROR: inline asm: unwinding asm is not supported
define void @f() {
  call void asm sideeffect unwind "nop", ""()
  ret void
}
