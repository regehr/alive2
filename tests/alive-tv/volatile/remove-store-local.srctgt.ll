define void @src() {
  %a = alloca i32
  store volatile i32 0, ptr %a
  ret void
}

define void @tgt() {
  ret void
}

; ERROR: Source and target don't have the same return domain
