; A store to the location of a volatile load can't be moved across it.
define void @src(ptr %p) {
  %a = alloca i32
  store i32 0, ptr %a
  %v = load volatile i32, ptr %a
  store i32 1, ptr %a
  ret void
}

define void @tgt(ptr %p) {
  %a = alloca i32
  store i32 1, ptr %a
  %v = load volatile i32, ptr %a
  ret void
}

; ERROR: Source is more defined than target
