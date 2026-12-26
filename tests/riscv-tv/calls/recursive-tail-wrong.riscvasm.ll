; ERROR: Source is more defined than target
; the asm adds 4 to %y instead of 3 before the recursive tail call

define i64 @f(i64 %x, i64 %y) {
  %c = icmp eq i64 %x, 0
  br i1 %c, label %a, label %b
a:
  ret i64 %y
b:
  %x1 = sub i64 %x, 1
  %y1 = add i64 %y, 3
  %r = tail call i64 @f(i64 %x1, i64 %y1)
  ret i64 %r
}
