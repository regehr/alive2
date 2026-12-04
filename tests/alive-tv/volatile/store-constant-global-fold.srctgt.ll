; A volatile store doesn't modify a constant global, so the stored value can't
; be forwarded.
@c = constant i32 0

define i32 @src(i32 noundef %x) {
  store volatile i32 %x, ptr @c
  %v = load i32, ptr @c
  ret i32 %v
}

define i32 @tgt(i32 noundef %x) {
  store volatile i32 %x, ptr @c
  ret i32 %x
}

; ERROR: Value mismatch
