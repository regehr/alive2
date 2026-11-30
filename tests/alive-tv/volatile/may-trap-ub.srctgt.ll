; UB after a volatile access cannot be hoisted above it.
define void @src(ptr %p) {
  %v = load volatile i32, ptr %p
  unreachable
}

define void @tgt(ptr %p) {
  unreachable
}

; ERROR: Source is more defined than target
