; llc rejects this, so the target is given as assembly
; ERROR: inline asm: a symbol can't be an output
define ptr @f() {
  %r = call ptr asm "", "=S"()
  ret ptr %r
}
