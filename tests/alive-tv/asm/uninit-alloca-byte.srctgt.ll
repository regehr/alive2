; TEST-ARGS: -tgt-is-asm
; SKIP-IDENTITY
; ERROR: Value mismatch

; A single-byte uninitialized alloca holds an arbitrary value, not 0.

define i8 @src() {
  ret i8 0
}

define i8 @tgt() {
  %p = alloca i8
  %v = load i8, ptr %p
  ret i8 %v
}
