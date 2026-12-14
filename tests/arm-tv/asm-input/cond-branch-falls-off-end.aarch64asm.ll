; CHECK: ERROR: Source is more defined than target
; the function ends in a conditional branch, so it can fall off its end
define void @f(i32 %x) {
  ret void
}
