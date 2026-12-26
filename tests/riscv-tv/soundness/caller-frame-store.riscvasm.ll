; ERROR: Source is more defined than target
; there are no stack arguments, so the memory at the entry SP is the caller's
define void @f() {
  ret void
}
