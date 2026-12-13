; CHECK: 1 incorrect transformations

; the assembly's offset is 8, not 4

@g = dso_local global [4 x i32] zeroinitializer

define ptr @f() {
  ret ptr getelementptr (i8, ptr @g, i64 4)
}
