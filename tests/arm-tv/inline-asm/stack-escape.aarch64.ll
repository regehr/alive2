; ERROR: inline asm: escaping scratch-stack addresses are not supported
; An address escaping the helper could access outside the sized scratch frame.
define ptr @f() {
  %r = call ptr asm "mov $0, sp", "=r"()
  ret ptr %r
}
