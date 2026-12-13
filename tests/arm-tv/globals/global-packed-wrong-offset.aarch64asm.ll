; CHECK: 1 incorrect transformations
;
; The pointer in g is at offset 1, but the assembly loads it from offset 8.
; The lifter used to lay g out as an unpacked struct, which moved the
; pointer to offset 8 and so approved this.
@x = global i64 0
@g = global <{ i8, ptr }> <{ i8 1, ptr @x }>, align 8

define ptr @f() {
  %p = getelementptr i8, ptr @g, i64 1
  %v = load ptr, ptr %p, align 1
  ret ptr %v
}
