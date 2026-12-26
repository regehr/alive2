; ERROR: Source is more defined than target
; %x is the only stack argument, so the asm's store is to the caller's frame
define i64 @f(i64 %0, i64 %1, i64 %2, i64 %3, i64 %4, i64 %5, i64 %6, i64 %7, i64 %x) {
  ret i64 %x
}
