; ERROR: inline asm: access above the inline asm's entry stack pointer is not supported
; Accessing the enclosing frame must not become artificial source UB.
define i64 @f() {
  %r = call i64 asm "ldr $0, [sp]", "=r,~{memory}"()
  ret i64 %r
}
