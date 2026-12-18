; CHECK: 1 incorrect transformations
;
; This returns g+4096: the adrp and the :lo12: operand have different
; offsets.
@g = external global [8192 x i8], align 16
define ptr @test() {
  ret ptr @g
}
