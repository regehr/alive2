; llc's jump table, with bit 0 of an entry set. jalr clears bit 0 of
; the address it jumps to, so this is still correct
define i32 @f(i32 %x, i32 %y) {
  switch i32 %x, label %d [
    i32 0, label %b0
    i32 1, label %b1
    i32 2, label %b2
    i32 3, label %b3
  ]
b0:
  %r0 = add i32 %y, 3
  ret i32 %r0
b1:
  %r1 = sub i32 %y, 10
  ret i32 %r1
b2:
  %r2 = xor i32 %y, 17
  ret i32 %r2
b3:
  %r3 = or i32 %y, 24
  ret i32 %r3
d:
  ret i32 -1
}
