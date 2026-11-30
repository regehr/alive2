; Volatile accesses to null are not UB.
define i32 @src() {
  %v = load volatile i32, ptr null
  ret i32 %v
}

define i32 @tgt() {
  unreachable
}

; ERROR: Source is more defined than target
