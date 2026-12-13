; CHECK: 1 correct transformations

; a negative offset folded into the symbol

@g = dso_local global [4 x i32] zeroinitializer

define ptr @f() {
  ret ptr getelementptr (i8, ptr @g, i64 -4)
}
