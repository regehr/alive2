; A volatile store may only modify memory where a non-volatile store would be
; legal. %p may point to read-only memory, so the value can't be forwarded.
define i32 @src(ptr %p, i32 %x) {
  store volatile i32 %x, ptr %p
  %v = load i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p, i32 %x) {
  store volatile i32 %x, ptr %p
  ret i32 %x
}

; ERROR: Target is more poisonous than source
