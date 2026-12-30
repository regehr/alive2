; CHECK: 1 incorrect transformations

; the assembly returns the address of @.LA, whose symbol is .L.LA, not of @A

@A = private constant i32 7
@.LA = private constant i32 8
define ptr @f() {
  ret ptr @A
}
