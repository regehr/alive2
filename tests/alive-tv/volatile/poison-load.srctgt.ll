; Volatile loads may return poison.
define i32 @src(ptr %p) {
  %v = load volatile i32, ptr %p
  %f = freeze i32 %v
  ret i32 %f
}

define i32 @tgt(ptr %p) {
  %v = load volatile i32, ptr %p
  ret i32 %v
}

; ERROR: Target is more poisonous than source
