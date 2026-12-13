; A volatile load may modify the memory it reads where a non-volatile store
; would be legal (LangRef), so a prior store can't be forwarded across it.
@g = global i32 0

define i32 @src() {
  store i32 1, ptr @g
  %v = load volatile i32, ptr @g
  %w = load i32, ptr @g
  ret i32 %w
}

define i32 @tgt() {
  store i32 1, ptr @g
  %v = load volatile i32, ptr @g
  ret i32 1
}

; ERROR: Value mismatch
