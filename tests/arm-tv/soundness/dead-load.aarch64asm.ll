; ERROR: Source is more defined than target
; the asm loads from %p, and nothing uses the value
define void @f(ptr %p) {
  ret void
}
