; the tiny code model makes llc address a dso_local global with
; "adr x0, g+8"

@g = dso_local global [4 x i32] zeroinitializer

define ptr @f() {
  ret ptr getelementptr (i8, ptr @g, i64 8)
}

!llvm.module.flags = !{!0}
!0 = !{i32 1, !"Code Model", i32 0}
