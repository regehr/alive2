; CHECK: 1 correct transformations
;
; A pointer at an unaligned offset in a packed struct. The lifter used to
; lay g out as an unpacked struct, whose size didn't match the source's.
@x = global i64 0
@g = global <{ i8, ptr }> <{ i8 1, ptr @x }>, align 8

define ptr @f() {
  %p = getelementptr i8, ptr @g, i64 1
  %v = load ptr, ptr %p, align 1
  ret ptr %v
}
