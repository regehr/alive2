; TEST-ARGS: -aarch64-min-jump-table-entries=4
;
; two jump tables in one function
define i32 @f(i32 %x, i32 %y, i32 %z) {
  switch i32 %x, label %mid [
    i32 0, label %a0
    i32 1, label %a1
    i32 2, label %a2
    i32 3, label %a3
  ]
a0:
  %p0 = add i32 %y, 3
  br label %mid
a1:
  %p1 = sub i32 %y, 10
  br label %mid
a2:
  %p2 = xor i32 %y, 17
  br label %mid
a3:
  %p3 = or i32 %y, 24
  br label %mid
mid:
  %v = phi i32 [ %y, %0 ], [ %p0, %a0 ], [ %p1, %a1 ], [ %p2, %a2 ], [ %p3, %a3 ]
  switch i32 %z, label %d [
    i32 4, label %b0
    i32 5, label %b1
    i32 6, label %b2
    i32 7, label %b3
  ]
b0:
  %r0 = shl i32 %v, 1
  ret i32 %r0
b1:
  %r1 = lshr i32 %v, 2
  ret i32 %r1
b2:
  %r2 = and i32 %v, 4095
  ret i32 %r2
b3:
  %r3 = add i32 %v, 99
  ret i32 %r3
d:
  ret i32 %v
}
