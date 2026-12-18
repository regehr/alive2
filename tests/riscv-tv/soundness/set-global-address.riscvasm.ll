; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; The .set makes this return h+4: the assembler emits relocations against
; h+4, not g. The lifter ignores symbol assignments.
@g = external global [4 x i32], align 16
define ptr @test() {
  ret ptr @g
}
