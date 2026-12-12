; TEST-ARGS: -tgt-is-asm

; Undef refinement must substitute a constant array for the nondeterministic
; initial memory, preserving its sort.

define i8 @src() {
  ret i8 undef
}

define i8 @tgt() {
  %p = alloca [2 x i8], align 1
  %v = load i8, ptr %p
  %r = or i8 %v, undef
  ret i8 %r
}
