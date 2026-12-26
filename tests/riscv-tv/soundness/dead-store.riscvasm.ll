; ERROR: Source is more defined than target
; the asm stores past the end of the stack, and nothing reads the value
define void @f(ptr %p) {
  ret void
}
