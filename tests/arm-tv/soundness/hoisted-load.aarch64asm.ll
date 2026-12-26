; ERROR: Source is more defined than target
; the asm loads from %p even when %c is false. the optimizer used to sink the
; load back into the branch, hiding the fault
define i64 @f(ptr %p, i1 zeroext %c) {
  br i1 %c, label %yes, label %no
yes:
  %v = load i64, ptr %p
  ret i64 %v
no:
  ret i64 0
}
