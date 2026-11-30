; Volatile accesses may trap, so stores to escaped memory can't be hoisted.
@g = global i32 0

define void @src(ptr %p) {
  %v = load volatile i32, ptr %p
  store i32 1, ptr @g
  ret void
}

define void @tgt(ptr %p) {
  store i32 1, ptr @g
  %v = load volatile i32, ptr %p
  ret void
}

; ERROR: Source is more defined than target
