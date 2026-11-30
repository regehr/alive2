define ptr @src(ptr %p) {
  %a = alloca i32
  store volatile ptr %a, ptr %p
  %v = load volatile ptr, ptr %p
  ret ptr %v
}

define ptr @tgt(ptr %p) {
  %a = alloca i32
  store volatile ptr %a, ptr %p
  %v = load volatile ptr, ptr %p
  ret ptr %a
}

; ERROR: Value mismatch
