; A volatile access does not prove the pointer is dereferenceable.
define void @src(ptr %p) {
  store volatile i32 0, ptr %p
  ret void
}

define void @tgt(ptr %p) {
  store volatile i32 0, ptr %p
  %v = load i32, ptr %p
  ret void
}

; ERROR: Source is more defined than target
