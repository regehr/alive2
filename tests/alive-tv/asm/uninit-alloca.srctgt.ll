; TEST-ARGS: -tgt-is-asm
; SKIP-IDENTITY
; ERROR: Value mismatch

; In asm mode there's no poison, but an uninitialized stack slot still holds
; an arbitrary value, not 0.

define i64 @src(i64 %x) {
  ret i64 %x
}

define i64 @tgt(i64 %x) {
  %p = alloca i64
  %v = load i64, ptr %p
  %r = or i64 %x, %v
  ret i64 %r
}
