; CHECK: 1 incorrect transformations
; the asm forms g+4, but the source returns g+8

@g = dso_local global [4 x i32] zeroinitializer

define ptr @f() {
  ret ptr getelementptr (i8, ptr @g, i64 8)
}
