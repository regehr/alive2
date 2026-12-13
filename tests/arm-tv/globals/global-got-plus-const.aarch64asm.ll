; CHECK: ERROR: GOT reference with an offset

@g = global [4 x i32] zeroinitializer

define ptr @f() {
  ret ptr @g
}
