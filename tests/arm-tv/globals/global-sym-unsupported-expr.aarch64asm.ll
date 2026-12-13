; CHECK: ERROR: unsupported symbol operand

@g = dso_local global [4 x i32] zeroinitializer

define ptr @f() {
  ret ptr @g
}
