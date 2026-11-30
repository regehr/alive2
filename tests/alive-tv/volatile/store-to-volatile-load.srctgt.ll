; The value of a volatile load is target-specific, e.g., an interrupt handler
; may have changed it.
define i32 @src(ptr %p) {
  store volatile i32 0, ptr %p
  %v = load volatile i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p) {
  store volatile i32 0, ptr %p
  %v = load volatile i32, ptr %p
  ret i32 0
}

; ERROR: Value mismatch
