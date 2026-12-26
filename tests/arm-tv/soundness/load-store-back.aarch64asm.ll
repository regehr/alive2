; ERROR: Source is more defined than target
; the asm stores the loaded value back, which faults if %p is read-only
define i64 @f(ptr %p) {
  %v = load i64, ptr %p
  ret i64 %v
}
