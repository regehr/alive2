; CHECK: 1 incorrect transformations
;
; The addi completing the address of x adds %lo(x) to a1, not to the
; register holding %hi(x).
@x = global i64 0

define ptr @f() {
  ret ptr @x
}
